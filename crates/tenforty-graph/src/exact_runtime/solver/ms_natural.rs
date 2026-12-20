//! Bind one authenticated state form's declarations to an immutable natural row.
//!
//! Every carrier comes from the verified manifest: a bound fact's concept names
//! the natural field it reads. Nothing here names a state or a concept.
use super::{federal::lookup, state_recipe::*, *};
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct MsInputs {
    pub supplied: Vec<String>,
    pub facts: Vec<(String, Amount)>,
    /// Values of naturals a bound fact reads that have no federal route
    /// (counts and state-only amounts), as the public row holds them.
    #[serde(default)]
    pub naturals: Vec<(String, Amount)>,
}

pub(super) struct MsContext<'a> {
    pub form: &'a Value,
    pub inputs: &'a MsInputs,
}

pub(super) struct BoundMs {
    pub recipe: StateRecipe,
    pub fixed: Vec<(NodeId, Amount)>,
    /// State-only naturals (no federal route) by field, with the fact node
    /// each one is written to. A solve may overlay any of them.
    pub axes: BTreeMap<String, NodeId>,
}

/// The manifest's spelling of a filing status.
fn public_status(status: FilingStatus) -> &'static str {
    match status {
        FilingStatus::Single => "Single",
        FilingStatus::MarriedJoint => "Married/Joint",
        FilingStatus::MarriedSeparate => "Married/Sep",
        FilingStatus::HeadOfHousehold => "Head_of_House",
        FilingStatus::QualifyingWidow => "Widow(er)",
    }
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
        if self.inputs.naturals.len() > 16 {
            return Err(invalid("invalid_config"));
        }
        let mut naturals = BTreeMap::new();
        for (name, amount) in &self.inputs.naturals {
            meter.charge(1).ok_or_else(|| invalid("resource_limit"))?;
            if name.len() > 64 || naturals.insert(name.as_str(), amount).is_some() {
                return Err(invalid("invalid_config"));
            }
        }
        let concept_fields = self.form["concept_fields"]
            .as_object()
            .ok_or_else(|| invalid("invalid_config"))?;
        let _ = details;
        let mut targets = HashSet::new();
        let mut axes = BTreeMap::new();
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
                    // A declared presence node records that the fact was given.
                    if let Some(presence) = fact["presence_node"].as_str() {
                        let node = lookup(graph, presence, None, meter)?;
                        if !targets.insert(node) {
                            return Err(Failure::Invalid("invalid_config", Some(node)));
                        }
                        fixed.push((
                            node,
                            Amount::F64 {
                                bits: format!("{:016x}", 1.0f64.to_bits()),
                            },
                        ));
                    }
                } else if matches!(spec.absence(status), crate::fact::Absence::Required) {
                    return Err(EvalError::RequiredFact(name.to_owned()).into());
                }
                continue;
            }
            if !active {
                continue;
            }
            let field = fact["concept"]
                .as_str()
                .and_then(|concept| concept_fields.get(concept))
                .and_then(|field| field.as_str())
                .ok_or(Failure::Invalid("invalid_config", Some(target)))?;
            let explicit = supplied.contains(field);
            if let Some(source) = primary.get(field).copied().flatten() {
                // A federal natural: copy its prepared value, after the
                // federal derivation (dividend lift, Schedule SE wages).
                carriers.push(Carrier {
                    source,
                    target,
                    supplied: explicit,
                });
            } else if let Some(amount) = naturals.remove(field) {
                // A natural with no federal route keeps its row value.
                let Amount::F64 { bits } = amount else {
                    return Err(Failure::Invalid("invalid_scalar", Some(target)));
                };
                if bits.len() != 16 {
                    return Err(Failure::Invalid("invalid_scalar", Some(target)));
                }
                axes.insert(field.to_owned(), target);
                let zero = decode_bits(bits)? == 0.0;
                if !zero || explicit {
                    meter.charge(1).ok_or(EvalError::ResourceLimit(target))?;
                    fixed.push((target, Amount::F64 { bits: bits.clone() }));
                }
            } else if explicit {
                return Err(Failure::Invalid("invalid_config", Some(target)));
            }
        }
        if !fixed_facts.is_empty() || !naturals.is_empty() {
            return Err(invalid("invalid_config"));
        }
        let jurisdiction = self.form["jurisdiction"]
            .as_str()
            .ok_or_else(|| invalid("invalid_config"))?;
        let status_name = public_status(status);
        let mut conditional = Vec::new();
        for fact in facts.iter().filter(|fact| fact["kind"] == "state") {
            let (Some(name), Some(field)) = (fact["node"].as_str(), fact["field"].as_str()) else {
                return Err(invalid("invalid_config"));
            };
            if self
                .inputs
                .facts
                .iter()
                .any(|(supplied, _)| supplied == name)
            {
                continue;
            }
            for condition in fact["required_when"].as_array().into_iter().flatten() {
                meter.charge(1).ok_or_else(|| invalid("resource_limit"))?;
                let Some(line) = condition["line"].as_str() else {
                    continue;
                };
                let applies = condition["statuses"]
                    .as_array()
                    .is_some_and(|statuses| statuses.iter().any(|item| item == status_name));
                if applies {
                    conditional.push((
                        lookup(graph, line, None, meter)?,
                        format!("state_facts.{jurisdiction}.{field}"),
                    ));
                }
            }
        }
        Ok(BoundMs {
            recipe: StateRecipe {
                carriers,
                conditional,
            },
            fixed,
            axes,
        })
    }

    /// Whether the form declares a perturbation-ownership rule for joint
    /// returns: its prepared joint facts cannot follow an income change.
    #[cfg(test)]
    pub(super) fn owns_joint_perturbation(&self) -> bool {
        self.form["planning"].as_array().is_some_and(|rules| {
            rules.iter().any(|rule| {
                rule["statuses"]
                    .as_array()
                    .is_some_and(|statuses| statuses.iter().any(|status| status == "Married/Joint"))
            })
        })
    }

    /// Whether an output node belongs to this state's form.
    pub(super) fn is_state_output(&self, name: &str) -> bool {
        self.form["node_prefix"]
            .as_str()
            .is_some_and(|prefix| name.starts_with(prefix))
    }

    /// The declared ownership refusal for a joint solve of a state-dependent
    /// output along `axis`, when the form's planning rule names the axis.
    pub(super) fn ownership_refusal(&self, axis: &str) -> Option<Failure> {
        let concept = self.form["concept_fields"].as_object().and_then(|fields| {
            fields
                .iter()
                .find(|(_, field)| field.as_str() == Some(axis))
                .map(|(concept, _)| concept.as_str())
        });
        let rule = self.form["planning"].as_array().and_then(|rules| {
            rules.iter().find(|rule| {
                rule["outputs"] == "state_dependent"
                    && rule["statuses"].as_array().is_some_and(|statuses| {
                        statuses.iter().any(|status| status == "Married/Joint")
                    })
                    && rule["concepts"].as_array().is_some_and(|concepts| {
                        concept.is_some_and(|concept| concepts.iter().any(|item| item == concept))
                    })
            })
        })?;
        let (Some(id), Some(message)) = (rule["id"].as_str(), rule["message"].as_str()) else {
            return None;
        };
        let mut record = StructuredError::new(
            ErrorKind::PlanningNeedsOwner,
            ErrorStage::Prepare,
            message.to_owned(),
        );
        record.identifier = Some(id.to_owned());
        Some(Failure::Structured(Box::new(record)))
    }

    #[cfg(test)]
    pub(super) fn refuse_mfj_solve(&self, state_output: bool, axis: &str) -> Failure {
        state_output
            .then(|| self.ownership_refusal(axis))
            .flatten()
            .unwrap_or_else(|| {
                Failure::Structured(Box::new(StructuredError::new(
                    ErrorKind::InvalidConfig,
                    ErrorStage::Prepare,
                    "This state's joint facts cannot follow a solved income change.".into(),
                )))
            })
    }
}
