//! Bind the authenticated Mississippi declarations to one immutable natural row.
use super::{federal::lookup, state_recipe::*, *};
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct MsInputs {
    pub supplied: Vec<String>,
    pub facts: Vec<(String, Amount)>,
}

pub(super) struct MsContext<'a> {
    pub form: &'a Value,
    pub inputs: &'a MsInputs,
}

pub(super) struct BoundMs {
    pub recipe: StateRecipe,
    pub fixed: Vec<(NodeId, Amount)>,
}

impl MsContext<'_> {
    pub(super) fn bind(
        &self,
        graph: &ExactGraph,
        status: FilingStatus,
        primary: &BTreeMap<&str, Option<NodeId>>,
        details: &federal::Details,
        meter: &WorkMeter,
    ) -> Result<BoundMs, Failure> {
        let facts = self.form["facts"]
            .as_array()
            .ok_or_else(|| invalid("invalid_config"))?;
        if self.inputs.supplied.len() > 64 || self.inputs.facts.len() > 16 {
            return Err(invalid("invalid_config"));
        }
        let mut supplied = HashSet::new();
        for name in &self.inputs.supplied {
            meter.charge(1).ok_or_else(|| invalid("resource_limit"))?;
            if name.len() > 64 || !supplied.insert(name.as_str()) {
                return Err(invalid("invalid_config"));
            }
        }
        let mut fixed_facts = BTreeMap::new();
        for (name, amount) in &self.inputs.facts {
            meter.charge(1).ok_or_else(|| invalid("resource_limit"))?;
            if name.len() > 128 || fixed_facts.insert(name.as_str(), amount).is_some() {
                return Err(invalid("invalid_config"));
            }
        }
        let mut targets = HashSet::new();
        let mut carriers = Vec::new();
        let mut fixed = Vec::new();
        for fact in facts {
            meter.charge(1).ok_or_else(|| invalid("resource_limit"))?;
            let kind = fact["kind"].as_str();
            if !matches!(kind, Some("bound" | "state")) {
                continue;
            }
            let name = fact["node"]
                .as_str()
                .ok_or_else(|| invalid("invalid_config"))?;
            let target = lookup(graph, name, None, meter)?;
            if !targets.insert(target) {
                return Err(Failure::Invalid("invalid_config", Some(target)));
            }
            let spec = graph
                .data
                .writable_fact(target)?
                .ok_or_else(|| invalid("invalid_config"))?;
            let active = spec.policies.iter().any(|policy| policy.status == status);
            if kind == Some("state") {
                let amount = fixed_facts.remove(name);
                if !active {
                    if amount.is_some() {
                        return Err(Failure::Invalid("invalid_config", Some(target)));
                    }
                    continue;
                }
                if let Some(amount) = amount {
                    // Inputs are frozen finite binary64 wire scalars. Bound the
                    // copy before keeping it in the immutable prepared row.
                    let Amount::F64 { bits } = amount else {
                        return Err(Failure::Invalid("invalid_scalar", Some(target)));
                    };
                    if bits.len() != 16 {
                        return Err(Failure::Invalid("invalid_scalar", Some(target)));
                    }
                    meter.charge(1).ok_or(EvalError::ResourceLimit(target))?;
                    fixed.push((target, Amount::F64 { bits: bits.clone() }));
                } else if matches!(spec.absence(status), crate::fact::Absence::Required) {
                    return Err(EvalError::RequiredFact(name.to_owned()).into());
                }
                continue;
            }
            if !active {
                continue;
            }
            let (field, fixed_value) = match fact["concept"].as_str() {
                Some("wages") => ("w2_income", None),
                Some("business-income") => ("self_employment_income", None),
                Some("rental-income") => ("rental_income", None),
                Some("taxable-interest") => ("taxable_interest", None),
                Some("tax-exempt-interest") => ("tax_exempt_interest", None),
                Some("other-schedule-1-income") => ("schedule_1_income", None),
                Some("ordinary-dividends") => ("ordinary_dividends", None),
                Some("dependent-count") => ("num_dependents", Some(f64::from(details.dependents))),
                Some("filer-age-65") => ("filer_65_or_older", Some(f64::from(details.filer_65))),
                Some("spouse-age-65") => ("spouse_65_or_older", Some(f64::from(details.spouse_65))),
                _ => return Err(Failure::Invalid("invalid_config", Some(target))),
            };
            let explicit = supplied.contains(field);
            if let Some(value) = fixed_value {
                if value != 0.0 || explicit {
                    meter.charge(1).ok_or(EvalError::ResourceLimit(target))?;
                    fixed.push((
                        target,
                        Amount::F64 {
                            bits: format!("{:016x}", value.to_bits()),
                        },
                    ));
                }
            } else {
                let source = primary
                    .get(field)
                    .copied()
                    .flatten()
                    .ok_or_else(|| invalid("unknown_input"))?;
                carriers.push(Carrier {
                    source,
                    target,
                    supplied: explicit,
                });
            }
        }
        if !fixed_facts.is_empty() {
            return Err(invalid("invalid_config"));
        }
        Ok(BoundMs {
            recipe: StateRecipe { carriers },
            fixed,
        })
    }

    pub(super) fn refuse_mfj_solve(&self, state_output: bool, axis: &str) -> Failure {
        let concept = match axis {
            "w2_income" => Some("wages"),
            "self_employment_income" => Some("business-income"),
            "ordinary_dividends" => Some("ordinary-dividends"),
            "qualified_dividends" => Some("qualified-dividends"),
            _ => None,
        };
        if state_output {
            if let Some(rule) = self.form["planning"].as_array().and_then(|rules| {
                rules.iter().find(|rule| {
                    rule["id"] == "ms_perturbation_ownership"
                        && rule["outputs"] == "state_dependent"
                        && rule["statuses"].as_array().is_some_and(|statuses| {
                            statuses.iter().any(|status| status == "Married/Joint")
                        })
                        && rule["concepts"].as_array().is_some_and(|concepts| {
                            concept
                                .is_some_and(|concept| concepts.iter().any(|item| item == concept))
                        })
                })
            }) {
                if let (Some(id), Some(message)) = (rule["id"].as_str(), rule["message"].as_str()) {
                    let mut record = StructuredError::new(
                        ErrorKind::PlanningNeedsOwner,
                        ErrorStage::Prepare,
                        message.to_owned(),
                    );
                    record.identifier = Some(id.to_owned());
                    return Failure::Structured(Box::new(record));
                }
            }
        }
        Failure::Structured(Box::new(StructuredError::new(
            ErrorKind::InvalidConfig,
            ErrorStage::Prepare,
            "Private MS natural solves require a non-joint filing status.".into(),
        )))
    }
}
