//! Test-only binding from raw federal fields to the shared natural preparer.
use super::{natural::*, *};
use crate::structured_error::ErrorStage;
use std::collections::BTreeMap;
#[cfg(test)]
use std::sync::LazyLock;

pub(super) type Routes = BTreeMap<String, Vec<String>>;
#[cfg(test)]
static ROUTES: LazyLock<BTreeMap<u16, Routes>> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../../tests/fixtures/gxk_federal_mappings.json"
    ))
    .expect("checked federal mapping fixture")
});

#[cfg(test)]
pub(super) fn federal_graph(year: u16) -> Result<ExactGraph, Failure> {
    let source = match year {
        2024 => include_str!("../../../../../src/tenforty/forms/us_tax_graph_2024.json"),
        2025 => include_str!("../../../../../src/tenforty/forms/us_tax_graph_2025.json"),
        _ => return Err(invalid("invalid_config")),
    };
    ExactGraph::load(source, ExactLimits::default()).map_err(Failure::Load)
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Itemized {
    pub regular: Amount,
    pub amt: Amount,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, deny_unknown_fields)]
pub(super) struct Details {
    pub itemized: Option<Itemized>,
    pub dependents: u32,
    pub ctc_dependents: Option<u32>,
    pub eic_children: Option<u32>,
    pub eic_eligible: Option<bool>,
    pub apart_last_six_months: Option<bool>,
    pub separation_agreement_or_decree: Option<bool>,
    pub separate_homes_at_year_end: Option<bool>,

    /// Auto 0, standard -1, itemized 1.
    pub deduction_choice: i8,
    pub filer_65: bool,
    pub spouse_65: bool,
    pub filer_blind: bool,
    pub spouse_blind: bool,
    pub filer_claimable: bool,
    pub spouse_claimable: bool,
    pub lived_with_spouse: bool,
    pub sstb: bool,
    /// Self-employment income split by spouse, each with a Schedule SE.
    pub split: bool,
}

#[derive(Clone, Copy)]
pub(super) struct FederalRow<'a> {
    pub graph: &'a ExactGraph,
    pub year: u16,
    pub status: FilingStatus,
    pub raw: &'a [(&'a str, Amount)],
    pub details: &'a Details,
    pub require: &'a [&'a str],
    pub routes: &'a Routes,
    pub ms: Option<&'a ms_natural::MsContext<'a>>,
    /// The tax lines a selected jurisdiction declares as carrying its zero
    /// tax, under a positive no-individual-income-tax declaration in the
    /// verified manifest; admitted as outputs only if they read no input.
    pub formless_outputs: &'a [NodeId],
}

struct Raw<'a> {
    node: Option<NodeId>,
    amount: &'a Amount,
    nonnegative: bool,
    /// A split-only field on a return that is not split: a zero placeholder
    /// the caller may send, never an input. Any other value is refused.
    placeholder: bool,
}

pub(super) struct BoundFederal<'a> {
    bindings: Bindings,
    /// Raw amount fields by primary node, and whether each is nonnegative.
    /// Any of them can be a solve axis.
    amounts: BTreeMap<&'a str, (NodeId, bool)>,
    raw: Vec<Raw<'a>>,
    copies: Vec<(NodeId, NodeId)>,
    fixed: [(NodeId, i64); 16],
    itemized: Option<(&'a Itemized, NodeId, NodeId)>,
    ms: Option<ms_natural::BoundMs>,
}

/// Whether a raw amount field must be nonnegative, or None if the field is
/// not a raw amount.
fn amount_sign(field: &str) -> Option<bool> {
    match field {
        "tax_exempt_interest"
        | "social_security_benefits"
        | "ira_distributions"
        | "taxable_ira_distributions"
        | "pensions"
        | "taxable_pensions"
        | "unemployment_compensation"
        | "qbi_w2_wages"
        | "qbi_ubia"
        | "state_and_local_taxes"
        | "qualified_tips"
        | "qualified_overtime"
        | "vehicle_loan_interest"
        | "collectibles_gain"
        | "unrecaptured_section_1250_gain" => Some(true),
        "w2_income"
        | "self_employment_income"
        | "qualified_dividends"
        | "ordinary_dividends"
        | "taxable_interest"
        | "short_term_capital_gains"
        | "long_term_capital_gains"
        | "schedule_1_income"
        | "rental_income"
        | "itemized_deductions"
        | "incentive_stock_option_gains" => Some(false),
        _ => None,
    }
}

/// The sign rule for a raw field that exists only on a return split by
/// spouse: each owner's own Schedule SE profit (signed) and covered wages
/// (nonnegative). Outside that mode these routes are zero placeholders, never
/// inputs or axes.
fn split_sign(field: &str) -> Option<bool> {
    match field {
        "schedule_se_filer_profit" | "spouse_self_employment_income" => Some(false),
        "schedule_se_ss_wages" | "spouse_social_security_wages" => Some(true),
        _ => None,
    }
}

/// Whether a node reads no input or fact at all (a jurisdiction with no income
/// tax computes its total as a literal zero, with nothing to prepare).
fn constant(
    graph: &crate::exact_graph::ExactGraphData,
    node: NodeId,
    meter: &WorkMeter,
) -> Result<bool, Failure> {
    let mut seen = HashSet::new();
    let mut pending = vec![node];
    while let Some(current) = pending.pop() {
        charge(node, meter)?;
        if !seen.insert(current) {
            continue;
        }
        let op = &graph
            .nodes
            .get(&current)
            .ok_or(EvalError::NodeNotFound(current))?
            .op;
        if matches!(
            op,
            Op::Input | Op::Fact { .. } | Op::Import { .. } | Op::Unimplemented { .. }
        ) {
            return Ok(false);
        }
        pending.extend(op.dependencies());
    }
    Ok(true)
}

impl<'a> FederalRow<'a> {
    fn bind(&self, outputs: &[NodeId], meter: &WorkMeter) -> Result<BoundFederal<'a>, Failure> {
        if !matches!(self.year, 2024 | 2025) {
            return Err(invalid("invalid_config"));
        }
        let graph = &self.graph.data;
        if !graph.meta.as_ref().is_some_and(|meta| {
            meta.year == Some(self.year) && meta.form_id.as_deref() == Some("resolved")
        }) {
            return Err(invalid("invalid_config"));
        }
        let site = outputs.first().copied().unwrap_or(0);
        let charge = || charge(site, meter);
        validate_outputs(self.graph, outputs, meter)?;
        for node in outputs {
            charge()?;
            let declared = graph.nodes[node].name.as_deref().is_some_and(|name| {
                name.starts_with("us_") || self.ms.is_some_and(|state| state.is_state_output(name))
            });
            let own_formless = self.formless_outputs.contains(node);
            if !declared && !(own_formless && constant(graph, *node, meter)?) {
                return Err(Failure::Invalid("invalid_config", Some(*node)));
            }
        }
        self.require_eic(outputs, meter)?;
        let mut primary = BTreeMap::new();
        let mut used = HashSet::new();
        let mut copies = Vec::new();
        for (field, names) in self.routes {
            let mut first = None;
            for name in names {
                charge()?;
                let node = lookup(self.graph, name, Some(site), meter)?;
                if !matches!(graph.nodes[&node].op, Op::Input) || !used.insert(node) {
                    return Err(Failure::Invalid("invalid_config", Some(node)));
                }
                if let Some(source) = first {
                    copies.push((source, node));
                } else {
                    first = Some(node);
                }
            }
            primary.insert(field.as_str(), first);
        }
        let id = |name| {
            primary
                .get(name)
                .copied()
                .flatten()
                .ok_or_else(|| invalid("unknown_input"))
        };
        let bindings = Bindings {
            wages: id("w2_income")?,
            self_employment: id("self_employment_income")?,
            qualified_dividends: id("qualified_dividends")?,
            ordinary_dividends: id("ordinary_dividends")?,
            se_wages: id("schedule_se_ss_wages")?,
            filer_profit: Some(id("schedule_se_filer_profit")?),
            spouse_profit: if self.details.split {
                if self.status != FilingStatus::MarriedJoint {
                    return Err(invalid("invalid_config"));
                }
                Some(id("spouse_self_employment_income")?)
            } else {
                None
            },
        };
        let split = self.details.split;
        let amounts = primary
            .iter()
            .filter_map(|(&field, node)| {
                let sign =
                    amount_sign(field).or_else(|| split.then(|| split_sign(field)).flatten());
                Some((field, ((*node)?, sign?)))
            })
            .collect();
        let mut seen = HashSet::new();
        let mut raw = Vec::new();
        for (field, amount) in self.raw {
            charge()?;
            let split_field = split_sign(field);
            let placeholder = split_field.is_some() && !self.details.split;
            // On a split return the household business income is derived
            // from the pair; a sent total would be silently replaced.
            if self.details.split && *field == "self_employment_income" {
                return Err(invalid("invalid_config"));
            }
            let nonnegative = amount_sign(field)
                .or(split_field)
                .ok_or_else(|| invalid("unknown_input"))?;
            if !seen.insert(field) {
                return Err(invalid("invalid_config"));
            }
            let node = primary
                .get(*field)
                .copied()
                .ok_or_else(|| invalid("unknown_input"))?;
            raw.push(Raw {
                node,
                amount,
                nonnegative,
                placeholder,
            });
        }
        let itemized = self
            .details
            .itemized
            .as_ref()
            .map(|itemized| {
                Ok::<_, Failure>((
                    itemized,
                    id("itemized_deductions")?,
                    id("itemized_amt_difference")?,
                ))
            })
            .transpose()?;
        let details = self.details;
        let ctc = details.ctc_dependents.unwrap_or(details.dependents);
        let other = details
            .dependents
            .checked_sub(ctc)
            .ok_or_else(|| invalid("invalid_config"))?;
        if !matches!(details.deduction_choice, -1..=1)
            || ((details.spouse_65 || details.spouse_blind)
                && !matches!(
                    self.status,
                    FilingStatus::MarriedJoint | FilingStatus::MarriedSeparate
                ))
            || (details.lived_with_spouse && !matches!(self.status, FilingStatus::MarriedSeparate))
        {
            return Err(invalid("invalid_config"));
        }
        let claimable = details.filer_claimable
            || (details.spouse_claimable && self.status == FilingStatus::MarriedJoint);
        if (details.spouse_claimable && self.status != FilingStatus::MarriedJoint)
            || (details.filer_claimable && self.status == FilingStatus::QualifyingWidow)
            || (claimable
                && (details.dependents > 0
                    || (details.eic_eligible == Some(true) && details.eic_children == Some(0))))
        {
            return Err(invalid("invalid_config"));
        }
        let eic = details
            .eic_children
            .filter(|_| details.eic_eligible == Some(true) && self.missing_eic_fact().is_none());
        let fixed = [
            (
                id("standard_or_itemized")?,
                i64::from(details.deduction_choice),
            ),
            (id("schedule_8812_qualifying_children")?, i64::from(ctc)),
            (id("schedule_8812_other_dependents")?, i64::from(other)),
            (
                id("schedule_eic_qualifying_children")?,
                i64::from(eic.unwrap_or(0)),
            ),
            (id("schedule_eic_eligible")?, i64::from(eic.is_some())),
            (
                id("apart_last_six_months")?,
                i64::from(details.apart_last_six_months == Some(true)),
            ),
            (
                id("separation_agreement_or_decree")?,
                i64::from(details.separation_agreement_or_decree == Some(true)),
            ),
            (
                id("separate_homes_at_year_end")?,
                i64::from(details.separate_homes_at_year_end == Some(true)),
            ),
            (id("filer_65_or_older")?, i64::from(details.filer_65)),
            (id("spouse_65_or_older")?, i64::from(details.spouse_65)),
            (id("filer_blind")?, i64::from(details.filer_blind)),
            (id("spouse_blind")?, i64::from(details.spouse_blind)),
            (
                id("filer_claimable_as_dependent")?,
                i64::from(details.filer_claimable),
            ),
            (
                id("spouse_claimable_as_dependent")?,
                i64::from(details.spouse_claimable),
            ),
            (
                id("lived_with_spouse")?,
                i64::from(details.lived_with_spouse),
            ),
            (id("qbi_is_sstb")?, i64::from(details.sstb)),
        ];
        let ms = self
            .ms
            .map(|ms| ms.bind(self.graph, self.status, &primary, details, meter))
            .transpose()?;
        Ok(BoundFederal {
            bindings,
            amounts,
            raw,
            copies,
            fixed,
            itemized,
            ms,
        })
    }

    fn missing_eic_fact(&self) -> Option<&'static str> {
        let d = self.details;
        let separate = matches!(self.status, FilingStatus::MarriedSeparate);
        let barred = d.apart_last_six_months == Some(false)
            && (d.separation_agreement_or_decree == Some(false)
                || d.separate_homes_at_year_end == Some(false));
        if d.eic_eligible == Some(false) || (separate && (d.eic_children == Some(0) || barred)) {
            return None;
        }
        if d.eic_eligible.is_none() {
            return Some("eitc_eligible");
        }
        if d.eic_children.is_none() {
            return Some("num_eitc_children");
        }
        if !separate
            || d.apart_last_six_months == Some(true)
            || (d.separation_agreement_or_decree == Some(true)
                && d.separate_homes_at_year_end == Some(true))
        {
            return None;
        }
        if d.apart_last_six_months.is_none() {
            return Some("apart_last_six_months");
        }
        if d.separation_agreement_or_decree.is_none() {
            return Some("separation_agreement_or_decree");
        }
        Some("separate_homes_at_year_end")
    }

    fn require_eic(&self, outputs: &[NodeId], meter: &WorkMeter) -> Result<(), Failure> {
        let Some(missing) = self.missing_eic_fact() else {
            return Ok(());
        };
        let graph = &self.graph.data;
        let eic = lookup(self.graph, "us_schedule_eic_EITC", Some(outputs[0]), meter)?;
        let mut seen = HashSet::new();
        let mut pending = Vec::new();
        for &node in outputs {
            charge(node, meter)?;
            pending.push(node);
        }
        while let Some(node) = pending.pop() {
            charge(node, meter)?;
            if node == eic {
                return Err(EvalError::RequiredFact(missing.into()).into());
            }
            if !seen.insert(node) {
                continue;
            }
            let op = &graph
                .nodes
                .get(&node)
                .ok_or(EvalError::NodeNotFound(node))?
                .op;
            for operand in op.dependencies() {
                charge(node, meter)?;
                pending.push(operand);
            }
        }
        Ok(())
    }

    fn natural<'b>(&'b self, bound: &'b BoundFederal<'b>) -> NaturalRow<'b> {
        NaturalRow {
            graph: self.graph,
            status: self.status,
            inputs: bound
                .ms
                .as_ref()
                .map_or(&[][..], |state| state.fixed.as_slice()),
            bindings: bound.bindings,
            require: self.require,
            federal: Some(bound),
            state: bound.ms.as_ref().map(|state| &state.recipe),
        }
    }

    #[cfg(test)]
    pub(super) fn with_prepared_direction<R>(
        &self,
        outputs: &[NodeId],
        axis: &str,
        direction: super::natural_direction::Direction,
        meter: &WorkMeter,
        consume: impl FnOnce(super::natural_direction::NaturalDirection<'_>) -> R,
    ) -> Result<R, Failure> {
        let bound = self.bind(outputs, meter)?;
        let natural = self.natural(&bound);
        if let Some(ms) = self
            .ms
            .as_ref()
            .filter(|ms| self.status == FilingStatus::MarriedJoint && ms.owns_joint_perturbation())
        {
            natural.validate(None, meter)?;
            let point = natural.prepare(None, meter)?;
            super::natural_direction::check_point_require(&point, self.require, meter)?;
            let state_output = outputs.iter().any(|node| {
                self.graph.data.nodes[node]
                    .name
                    .as_deref()
                    .is_some_and(|name| ms.is_state_output(name))
            });
            return Err(ms.refuse_mfj_solve(state_output, axis));
        }
        let node = match axis {
            "w2_income" => bound.bindings.wages,
            "self_employment_income" => bound.bindings.self_employment,
            "qualified_dividends" => bound.bindings.qualified_dividends,
            "ordinary_dividends" => bound.bindings.ordinary_dividends,
            _ => return Err(invalid("invalid_axis")),
        };
        natural
            .prepare_direction(node, direction, meter)
            .map(consume)
    }

    #[cfg(test)]
    pub(super) fn point(&self, outputs: &[NodeId], work: u64) -> Result<Exact, Failure> {
        let limits = self.graph.limits;
        let meter = WorkMeter::new(limits, work.min(limits.eval_work));
        self.point_with_meter(outputs, &meter)
    }

    pub(super) fn point_with_meter(
        &self,
        outputs: &[NodeId],
        meter: &WorkMeter,
    ) -> Result<Exact, Failure> {
        let bound = self
            .bind(outputs, meter)
            .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        self.natural(&bound).point(outputs, meter)
    }

    #[cfg(test)]
    pub(super) fn solve(&self, outputs: &[NodeId], axis: &str, config: Config) -> Outcome {
        let limits = self.graph.limits;
        let meter = WorkMeter::new(limits, config.work.min(limits.eval_work));
        self.solve_with_meter(outputs, axis, config, &meter)
    }

    pub(super) fn solve_with_meter(
        &self,
        outputs: &[NodeId],
        axis: &str,
        config: Config,
        meter: &WorkMeter,
    ) -> Outcome {
        let bound = match self.bind(outputs, meter) {
            Ok(bound) => bound,
            Err(error) => {
                return Outcome {
                    result: Err(error.at_stage(ErrorStage::Prepare)),
                    stats: Stats::default(),
                    work: meter.spent(),
                }
            }
        };
        let natural = self.natural(&bound);
        if let Some(ms) = self.ms {
            use crate::structured_error::ErrorStage;
            let preflight = natural
                .validate(None, meter)
                .and_then(|()| natural.prepare(None, meter))
                .map_err(|error| error.at_stage(ErrorStage::Prepare))
                .and_then(|snapshot| {
                    let conditional = natural
                        .state
                        .map_or(&[][..], |state| state.conditional.as_slice());
                    evaluate_prepared(snapshot, &[], self.require, conditional, meter)
                });
            // A joint return whose form declares an ownership rule cannot vary
            // income for a state-dependent output. A federal-only output goes
            // ahead; the form's Require invariants decide each candidate.
            let rejection = preflight.err().or_else(|| {
                let state_output = outputs.iter().any(|node| {
                    self.graph.data.nodes[node]
                        .name
                        .as_deref()
                        .is_some_and(|name| ms.is_state_output(name))
                });
                (self.status == FilingStatus::MarriedJoint && state_output)
                    .then(|| ms.ownership_refusal(axis))
                    .flatten()
            });
            if let Some(error) = rejection {
                return Outcome {
                    result: Err(error),
                    stats: Stats::default(),
                    work: meter.spent(),
                };
            }
        }
        let node = match axis {
            "w2_income" => bound.bindings.wages,
            "self_employment_income" if bound.bindings.spouse_profit.is_none() => {
                bound.bindings.self_employment
            }
            "filer_self_employment_income" if bound.bindings.spouse_profit.is_some() => {
                bound.filer_profit()
            }
            "filer_social_security_wages" if bound.bindings.spouse_profit.is_some() => {
                bound.bindings.se_wages
            }
            // The preparation's own routes are never public axes: the filer's
            // pair is named by its public fields above.
            "self_employment_income"
            | "filer_self_employment_income"
            | "filer_social_security_wages"
            | "schedule_se_filer_profit"
            | "schedule_se_ss_wages" => {
                return Outcome {
                    result: Err(invalid("invalid_axis")),
                    stats: Stats::default(),
                    work: meter.spent(),
                }
            }
            "qualified_dividends" => bound.bindings.qualified_dividends,
            "ordinary_dividends" => bound.bindings.ordinary_dividends,
            field => match bound
                .amounts
                .get(field)
                .map(|&(node, _)| node)
                .or_else(|| bound.ms.as_ref().and_then(|ms| ms.axes.get(field).copied()))
            {
                Some(node) => node,
                None => {
                    return Outcome {
                        result: Err(invalid("invalid_axis")),
                        stats: Stats::default(),
                        work: meter.spent(),
                    }
                }
            },
        };
        let runtime = ExactRuntime::new(self.graph, self.status);
        solve_with_meter(&runtime, outputs, &[node], config, Some(&natural), meter)
    }
}

impl BoundFederal<'_> {
    /// Whether a node is a raw amount axis with no preparation of its own,
    /// and so whether a candidate may overlay it. Prepared itemized carriers
    /// are held fixed.
    fn filer_profit(&self) -> NodeId {
        self.bindings
            .filer_profit
            .expect("a bound federal row binds the filer's Schedule SE profit")
    }

    pub(super) fn plain_axis(&self, node: NodeId) -> bool {
        if self.bindings.spouse_profit.is_some()
            && (node == self.filer_profit() || node == self.bindings.se_wages)
        {
            return true;
        }
        let natural = [
            self.bindings.wages,
            self.bindings.self_employment,
            self.bindings.qualified_dividends,
            self.bindings.ordinary_dividends,
            self.bindings.se_wages,
        ];
        let state = self
            .ms
            .as_ref()
            .is_some_and(|ms| ms.axes.values().any(|&axis| axis == node));
        !natural.contains(&node)
            && (state || self.amounts.values().any(|&(axis, _)| axis == node))
            && self
                .itemized
                .is_none_or(|(_, regular, difference)| node != regular && node != difference)
    }

    /// Refuse a negative candidate on a nonnegative raw amount axis.
    pub(super) fn check_axis_value(
        &self,
        node: NodeId,
        value: &Exact,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        let nonnegative = self
            .amounts
            .values()
            .any(|&(axis, nonnegative)| axis == node && nonnegative);
        let site = OperationSite {
            node,
            meter: Some(meter),
        };
        if nonnegative && value.lt(&Exact::zero(), site)? {
            return Err(Failure::Invalid("invalid_scalar", Some(node)));
        }
        Ok(())
    }

    #[cfg(test)]
    pub(super) fn copy_routes(&self) -> &[(NodeId, NodeId)] {
        &self.copies
    }

    pub(super) fn populate_raw(
        &self,
        values: &mut HashMap<NodeId, Exact>,
        overlay: Option<NodeId>,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        for raw in &self.raw {
            let node = raw.node.unwrap_or(self.bindings.wages);
            charge(node, meter)?;
            if raw.node.is_some() && raw.node == overlay {
                continue;
            }
            let site = OperationSite {
                node,
                meter: Some(meter),
            };
            let value = raw.amount.read(site, meter)?;
            let zero = Exact::zero();
            if raw.placeholder {
                if value.compare(&zero, site)? != Some(Ordering::Equal) {
                    return Err(Failure::Invalid("invalid_config", raw.node));
                }
                continue;
            }
            if raw.nonnegative && value.lt(&zero, site)? {
                return Err(Failure::Invalid("invalid_scalar", raw.node));
            }
            if let Some(node) = raw.node {
                values.insert(node, value);
            } else if value.compare(&zero, site)? != Some(Ordering::Equal) {
                return Err(invalid("unknown_input"));
            }
        }
        for (node, value) in self.fixed {
            charge(node, meter)?;
            values.insert(
                node,
                candidate(
                    value as f64,
                    OperationSite {
                        node,
                        meter: Some(meter),
                    },
                    meter,
                )?,
            );
        }
        if let Some((pair, regular, difference)) = self.itemized {
            let site = OperationSite {
                node: regular,
                meter: Some(meter),
            };
            if let Some(legacy) = values.get(&regular) {
                if legacy.compare(&Exact::zero(), site)? != Some(Ordering::Equal) {
                    return Err(Failure::Invalid("invalid_config", Some(regular)));
                }
            }
            charge(regular, meter)?;
            let regular_value = pair.regular.read(site, meter)?;
            let site = OperationSite {
                node: difference,
                meter: Some(meter),
            };
            charge(difference, meter)?;
            let amt = pair.amt.read(site, meter)?;
            if regular_value.lt(&Exact::zero(), site)? || amt.lt(&Exact::zero(), site)? {
                return Err(Failure::Invalid("invalid_scalar", Some(regular)));
            }
            let diff = regular_value.sub(&amt, site)?;
            values.insert(regular, regular_value);
            values.insert(difference, diff);
        }
        Ok::<_, Failure>(())
    }

    pub(super) fn fanout(
        &self,
        values: &mut HashMap<NodeId, Exact>,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        for &(from, to) in &self.copies {
            charge(to, meter)?;
            if let Some(value) = values.get(&from) {
                meter
                    .charge_estimate(value.bits())
                    .ok_or(EvalError::ResourceLimit(to))?;
                values.insert(to, value.clone());
            }
        }
        Ok::<_, Failure>(())
    }
}

fn charge(node: NodeId, meter: &WorkMeter) -> Result<(), Failure> {
    meter
        .charge(1)
        .ok_or_else(|| EvalError::ResourceLimit(node).into())
}

pub(super) fn lookup(
    graph: &ExactGraph,
    name: &str,
    site: Option<NodeId>,
    meter: &WorkMeter,
) -> Result<NodeId, Failure> {
    // Graph's current lookup scans nodes. Reserve the worst case, independent
    // of hash iteration or where the requested name happens to be stored.
    meter
        .charge(graph.data.nodes.len() as u64)
        .ok_or(Failure::Invalid("resource_limit", site))?;
    graph
        .data
        .node_id_by_name(name)
        .ok_or_else(|| invalid("unknown_input"))
}

#[cfg(test)]
pub(super) fn fixture_routes(year: u16) -> &'static Routes {
    &ROUTES[&year]
}
