//! Private shadow return preparation in Rust (tenforty-6j67.3).
//!
//! Driven strictly by the authenticated manifest + exact graph from
//! `crate::fact_manifest` with zero per-state or per-field hardcoding.
//! Exposed only to tests (and a private `_qa_shadow_prepare` test-support hook
//! under `feature = "python"`). Python still decides every public result.

use crate::canonical_float::canonical_f64_decimal;
use crate::eval::Runtime;
use crate::exact_graph::ExactGraph;
use crate::exact_limits::{OperationSite, WorkMeter};
use crate::exact_number::Exact;
use crate::fact::{Absence, FactUnit, INTEGER_LIMIT};
use crate::fact_manifest::{
    load_authenticated_pair, parse_status, ConceptUnit, Condition, DerivationKind, FederalSource,
    InputOp, PolicyProvenance, Quantity, ReportCondition, ValidatedForm,
    ValidatedInvariantQuantity, ValidatedManifest, ValidatedRequiredWhen, COMPONENT_PARTS,
};
use crate::graph::{FilingStatus, NodeId};
use crate::operation_math::Scalar;
use crate::shipped::shipped;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::OnceLock;

const MAX_REQUEST_BYTES: usize = 64 * 1024;
const MAX_MAP_ENTRIES: usize = 64;
const MAX_KEY_LEN: usize = 128;

static CACHED_PAIRS: [OnceLock<(ExactGraph, ValidatedManifest)>; 2] =
    [OnceLock::new(), OnceLock::new()];

fn authenticated_pair(year: u16) -> Result<&'static (ExactGraph, ValidatedManifest), ShadowError> {
    let Some((slot, graph_json, manifest_json)) = shipped(year) else {
        return Err(ShadowError::new(
            "unsupported_return",
            "prepare",
            "year",
            format!("Unsupported tax year {year}"),
        ));
    };
    let cell = &CACHED_PAIRS[slot];
    if cell.get().is_none() {
        let pair = load_authenticated_pair(year, graph_json, manifest_json).map_err(|e| {
            ShadowError::new(
                "internal_error",
                "prepare",
                "manifest",
                format!("Failed to authenticate manifest for {year}: {e}"),
            )
        })?;
        let _ = cell.set(pair);
    }
    Ok(cell.get().expect("initialized above"))
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ShadowRequest {
    pub(crate) year: u16,
    pub(crate) jurisdiction: String,
    pub(crate) status: String,
    #[serde(default = "default_deduction_choice")]
    pub(crate) standard_or_itemized: String,
    #[serde(default)]
    pub(crate) naturals: BTreeMap<String, Value>,
    #[serde(default)]
    pub(crate) supplied_naturals: BTreeSet<String>,
    #[serde(default)]
    pub(crate) state_facts: BTreeMap<String, Value>,
    #[serde(default)]
    pub(crate) eitc_determined: bool,
}

fn default_deduction_choice() -> String {
    "Auto".to_owned()
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub(crate) struct ShadowError {
    pub(crate) kind: String,
    pub(crate) stage: String,
    pub(crate) field: Option<String>,
    pub(crate) message: String,
}

impl ShadowError {
    fn new(
        kind: impl Into<String>,
        stage: impl Into<String>,
        field: impl Into<String>,
        message: impl Into<String>,
    ) -> Self {
        Self {
            kind: kind.into(),
            stage: stage.into(),
            field: Some(field.into()),
            message: message.into(),
        }
    }

    /// The request as a whole is invalid, as a model validator refuses it:
    /// no one field carries the error.
    fn invalid_request(message: impl Into<String>) -> Self {
        Self {
            kind: "validation_error".into(),
            stage: "prepare".into(),
            field: None,
            message: message.into(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct ShadowOutput {
    pub(crate) outcome: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) normalized_inputs: Option<BTreeMap<String, String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) presence_flags: Option<BTreeMap<String, String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) bound_facts: Option<BTreeMap<String, String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) federal_inputs: Option<BTreeMap<String, String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) assumptions: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) error: Option<ShadowError>,
}

impl ShadowOutput {
    fn err(error: ShadowError) -> Self {
        Self {
            outcome: "error".into(),
            normalized_inputs: None,
            presence_flags: None,
            bound_facts: None,
            federal_inputs: None,
            assumptions: None,
            error: Some(error),
        }
    }
}

fn format_exact(value: &Exact) -> String {
    let ratio = value.wire();
    if ratio.d == "1" {
        ratio.n
    } else {
        format!("{}/{}", ratio.n, ratio.d)
    }
}

fn exact_from_i64(value: i64, meter: &WorkMeter) -> Exact {
    Exact::normalize(
        num_bigint::BigInt::from(value),
        num_bigint::BigInt::from(1),
        meter,
    )
    .expect("small integer fits within exact limits")
}

fn exact_is_positive(value: &Exact) -> bool {
    let ratio = value.wire();
    ratio.n != "0" && !ratio.n.starts_with('-')
}

fn parse_exact_for_unit(
    field_path: &str,
    raw: &Value,
    unit: FactUnit,
    whole_dollars: bool,
    nonnegative: bool,
    meter: &WorkMeter,
) -> Result<(Exact, Option<i128>), ShadowError> {
    match unit {
        FactUnit::Bool => {
            let Some(b) = raw.as_bool() else {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} requires a boolean value"),
                ));
            };
            let int_val = i128::from(b);
            Ok((exact_from_i64(i64::from(b), meter), Some(int_val)))
        }
        FactUnit::Count => {
            if raw.is_boolean() {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} requires a non-negative integer count, not bool"),
                ));
            }
            let int_val = raw
                .as_i64()
                .map(i128::from)
                .or_else(|| {
                    raw.as_f64().and_then(|f| {
                        if f.is_finite() && f.fract() == 0.0 {
                            Some(f as i128)
                        } else {
                            None
                        }
                    })
                })
                .ok_or_else(|| {
                    ShadowError::new(
                        "unsupported_input",
                        "prepare",
                        field_path,
                        format!("{field_path} requires an integer count"),
                    )
                })?;
            if !(0..INTEGER_LIMIT).contains(&int_val) {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} count {int_val} out of range"),
                ));
            }
            Ok((exact_from_i64(int_val as i64, meter), Some(int_val)))
        }
        FactUnit::Dollars => {
            if raw.is_boolean() {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} requires a finite dollar amount, not bool"),
                ));
            }
            let f = raw.as_f64().ok_or_else(|| {
                ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} requires a finite dollar amount"),
                )
            })?;
            if !f.is_finite() {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} must be finite"),
                ));
            }
            if nonnegative && f < 0.0 {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} must be non-negative"),
                ));
            }
            if whole_dollars && f.fract() != 0.0 {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} requires whole dollars"),
                ));
            }
            let dec = canonical_f64_decimal(f).map_err(|_| {
                ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!("{field_path} must be finite"),
                )
            })?;
            let exact = Exact::from_decimal(dec, meter).map_err(|_| {
                ShadowError::new(
                    "resource_limit",
                    "prepare",
                    field_path,
                    format!("{field_path} exceeded exact decimal limit"),
                )
            })?;
            let ratio = exact.wire();
            let int_opt = if ratio.d == "1" {
                ratio.n.parse::<i128>().ok()
            } else {
                None
            };
            Ok((exact, int_opt))
        }
    }
}

fn exact_is_zero(value: &Exact) -> bool {
    value.wire().n == "0"
}

fn concept_fact_unit(unit: ConceptUnit) -> FactUnit {
    match unit {
        ConceptUnit::Boolean => FactUnit::Bool,
        ConceptUnit::Money => FactUnit::Dollars,
        ConceptUnit::NumberOfPeople => FactUnit::Count,
    }
}

/// The federal input lowering a manifest declares, evaluated for one request:
/// each concept's normalized or derived value, and each internal derivation.
struct Lowering<'a> {
    manifest: &'a ValidatedManifest,
    request: &'a ShadowRequest,
    status: FilingStatus,
    meter: &'a WorkMeter,
    values: HashMap<String, Exact>,
}

impl<'a> Lowering<'a> {
    fn new(
        manifest: &'a ValidatedManifest,
        request: &'a ShadowRequest,
        status: FilingStatus,
        meter: &'a WorkMeter,
    ) -> Result<Self, ShadowError> {
        if !crate::fact_manifest::DEDUCTION_ELECTIONS
            .contains(&request.standard_or_itemized.as_str())
        {
            return Err(ShadowError::new(
                "unsupported_input",
                "prepare",
                "standard_or_itemized",
                format!(
                    "standard_or_itemized {:?} is not Auto, Standard or Itemized",
                    request.standard_or_itemized
                ),
            ));
        }
        for derivation in &manifest.derivations.ordered {
            if derivation.kind != DerivationKind::Concept {
                continue;
            }
            let Some(concept) = manifest.concepts.get(&derivation.id) else {
                continue;
            };
            if request
                .naturals
                .get(&concept.field)
                .is_some_and(|v| !v.is_null())
            {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    concept.field.clone(),
                    format!("{} is derived and cannot be supplied", concept.field),
                ));
            }
        }
        let mut lowering = Self {
            manifest,
            request,
            status,
            meter,
            values: HashMap::new(),
        };
        // Every supplied natural is parsed against its concept's unit and
        // domain, read or not, as the public model validates every field.
        for id in manifest.concepts.keys() {
            if lowering.is_derived(id) {
                continue;
            }
            match COMPONENT_PARTS
                .iter()
                .find(|(component, _)| component == id)
            {
                Some((_, parts)) => {
                    for part in *parts {
                        lowering.component(id, part)?;
                    }
                }
                None => {
                    lowering.raw(id)?;
                }
            }
        }
        lowering.check_federal_invariants()?;
        for derivation in &manifest.derivations.ordered {
            let value = lowering.derive(&derivation.id)?;
            lowering.values.insert(derivation.id.clone(), value);
        }
        Ok(lowering)
    }

    fn site(&self) -> OperationSite<'a> {
        OperationSite {
            node: 0,
            meter: Some(self.meter),
        }
    }

    fn limit(&self, field: &str) -> ShadowError {
        ShadowError::new(
            "resource_limit",
            "prepare",
            field,
            format!("{field} exceeded exact arithmetic limits"),
        )
    }

    fn field(&self, concept: &str) -> &'a str {
        self.manifest
            .concepts
            .get(concept)
            .map_or("", |c| c.field.as_str())
    }

    fn raw_present(&self, concept: &str) -> bool {
        self.request
            .naturals
            .get(self.field(concept))
            .is_some_and(|v| !v.is_null())
    }

    fn is_derived(&self, concept: &str) -> bool {
        self.manifest
            .derivations
            .defining(concept)
            .is_some_and(|d| d.kind == DerivationKind::Concept)
    }

    fn raw(&self, concept: &str) -> Result<Option<Exact>, ShadowError> {
        let Some(meta) = self.manifest.concepts.get(concept) else {
            return Ok(None);
        };
        let Some(raw) = self
            .request
            .naturals
            .get(&meta.field)
            .filter(|v| !v.is_null())
        else {
            return Ok(None);
        };
        let (exact, _) = parse_exact_for_unit(
            &meta.field,
            raw,
            concept_fact_unit(meta.unit),
            false,
            meta.nonnegative_public_amount,
            self.meter,
        )?;
        Ok(Some(exact))
    }

    fn component(&self, concept: &str, part: &str) -> Result<Option<Exact>, ShadowError> {
        let field = self.field(concept);
        let Some(raw) = self.request.naturals.get(field).filter(|v| !v.is_null()) else {
            return Ok(None);
        };
        let parts = COMPONENT_PARTS
            .iter()
            .find(|(id, _)| *id == concept)
            .map_or(&[][..], |(_, parts)| *parts);
        let Some(object) = raw
            .as_object()
            .filter(|o| o.len() == parts.len() && parts.iter().all(|p| o.contains_key(*p)))
        else {
            return Err(ShadowError::new(
                "unsupported_input",
                "prepare",
                field,
                format!("{field} requires exactly the parts {parts:?}"),
            ));
        };
        let path = format!("{field}.{part}");
        let (exact, _) = parse_exact_for_unit(
            &path,
            &object[part],
            FactUnit::Dollars,
            false,
            true,
            self.meter,
        )?;
        Ok(Some(exact))
    }

    /// A concept's value as every reader sees it: derived, normalized, or as
    /// supplied, and 0 when absent.
    fn value(&mut self, concept: &str) -> Result<Exact, ShadowError> {
        if let Some(value) = self.values.get(concept) {
            return Ok(value.clone());
        }
        if self.manifest.derivations.defining(concept).is_some() {
            let value = self.derive(concept)?;
            self.values.insert(concept.to_owned(), value.clone());
            return Ok(value);
        }
        Ok(self.raw(concept)?.unwrap_or_else(Exact::zero))
    }

    fn derive(&mut self, id: &str) -> Result<Exact, ShadowError> {
        let manifest = self.manifest;
        let Some(derivation) = manifest.derivations.get(id) else {
            return Ok(Exact::zero());
        };
        let own = (derivation.kind == DerivationKind::Normalize).then_some(id);
        let value = self.quantity(&derivation.value, own)?;
        let in_domain = match derivation.unit {
            FactUnit::Dollars => true,
            FactUnit::Count => {
                let ratio = value.wire();
                ratio.d == "1"
                    && ratio
                        .n
                        .parse::<i128>()
                        .is_ok_and(|n| (0..INTEGER_LIMIT).contains(&n))
            }
            FactUnit::Bool => {
                let ratio = value.wire();
                ratio.d == "1" && (ratio.n == "0" || ratio.n == "1")
            }
        };
        if !in_domain {
            return Err(ShadowError::new(
                "invariant_failed",
                "prepare",
                id,
                format!(
                    "{id} is {} but must be a {:?} value",
                    format_exact(&value),
                    derivation.unit
                ),
            ));
        }
        Ok(value)
    }

    fn present(&self, q: &Quantity, own: Option<&str>) -> bool {
        match q {
            Quantity::Concept(id) if own == Some(id.as_str()) || !self.is_derived(id) => {
                self.raw_present(id)
            }
            Quantity::Component(id, _) => self.raw_present(id),
            _ => true,
        }
    }

    fn quantity(&mut self, q: &Quantity, own: Option<&str>) -> Result<Exact, ShadowError> {
        Ok(match q {
            Quantity::Concept(id) if own == Some(id.as_str()) => {
                self.raw(id)?.unwrap_or_else(Exact::zero)
            }
            Quantity::Concept(id) => self.value(id)?,
            Quantity::Component(id, part) => self.component(id, part)?.unwrap_or_else(Exact::zero),
            Quantity::Integer(n) => exact_from_i64(*n, self.meter),
            Quantity::Subtract(a, b) => {
                let left = self.quantity(a, own)?;
                let right = self.quantity(b, own)?;
                left.sub(&right, self.site())
                    .map_err(|_| self.limit("derivation"))?
            }
            Quantity::Max(items) => {
                let mut best: Option<Exact> = None;
                for item in items {
                    let value = self.quantity(item, own)?;
                    best = Some(match best {
                        None => value,
                        Some(current) => current
                            .max_value(&value, self.site())
                            .map_err(|_| self.limit("derivation"))?,
                    });
                }
                best.unwrap_or_else(Exact::zero)
            }
            Quantity::Coalesce(items) => match items.iter().find(|i| self.present(i, own)) {
                Some(item) => self.quantity(item, own)?,
                None => Exact::zero(),
            },
            Quantity::If(when, then, otherwise) => {
                if self.condition(when, own)? {
                    self.quantity(then, own)?
                } else {
                    self.quantity(otherwise, own)?
                }
            }
            Quantity::DeductionCase(values) => exact_from_i64(
                values
                    .get(&self.request.standard_or_itemized)
                    .copied()
                    .unwrap_or_default(),
                self.meter,
            ),
        })
    }

    fn condition(&mut self, c: &Condition, own: Option<&str>) -> Result<bool, ShadowError> {
        Ok(match c {
            Condition::Present(id) => self.raw_present(id),
            Condition::True(id) => {
                let value = if own == Some(id.as_str()) {
                    self.raw(id)?.unwrap_or_else(Exact::zero)
                } else {
                    self.value(id)?
                };
                !exact_is_zero(&value)
            }
            Condition::Nonzero(q) => !exact_is_zero(&self.quantity(q, own)?),
            Condition::StatusIn(statuses) => statuses.contains(&self.status),
            Condition::All(items) => {
                for item in items {
                    if !self.condition(item, own)? {
                        return Ok(false);
                    }
                }
                true
            }
            Condition::Not(inner) => !self.condition(inner, own)?,
        })
    }

    /// `federal.invariants`, on the raw supplied counts before any
    /// derivation: an omitted operand reads 0, and an invariant applies only
    /// while each of its `when_present` concepts is supplied.
    fn check_federal_invariants(&self) -> Result<(), ShadowError> {
        for invariant in &self.manifest.federal_invariants {
            if !invariant.statuses.contains(&self.status)
                || !invariant.when_present.iter().all(|c| self.raw_present(c))
            {
                continue;
            }
            for (left, op, right) in &invariant.predicates {
                let left_value = self.raw(left)?.unwrap_or_else(Exact::zero);
                let right_value = self.raw(right)?.unwrap_or_else(Exact::zero);
                let holds = match op {
                    InputOp::Le => left_value
                        .le(&right_value, self.site())
                        .map_err(|_| self.limit("federal invariant"))?,
                };
                if !holds {
                    return Err(ShadowError::invalid_request(invariant.message.clone()));
                }
            }
        }
        Ok(())
    }

    /// The `federal.reported_when` ids whose condition holds.
    fn federal_assumptions(&mut self) -> Result<Vec<String>, ShadowError> {
        let manifest = self.manifest;
        let mut ids = Vec::new();
        for reported in &manifest.federal_reported_when {
            if self.reported(&reported.condition, &BTreeSet::new())? {
                ids.push(reported.id.clone());
            }
        }
        Ok(ids)
    }

    /// Whether a reader of `concept` was handed it by the caller, before any
    /// derivation or default.
    fn explicitly_supplied(&self, concept: &str) -> bool {
        !self.is_derived(concept)
            && self.raw_present(concept)
            && self.request.supplied_naturals.contains(self.field(concept))
    }

    /// The `federal.facts` writes as (node name, node, value): only nonzero
    /// values, after derivation.
    fn federal_writes(&mut self) -> Result<FederalWrites, ShadowError> {
        let manifest = self.manifest;
        let mut writes = Vec::new();
        for fact in &manifest.federal_facts {
            let value = match &fact.source {
                FederalSource::Concept(concept) => self.value(concept)?,
                FederalSource::Derivation(id) => self.value(id)?,
            };
            if !exact_is_zero(&value) {
                writes.push((fact.node_name.clone(), fact.node_id, value));
            }
        }
        Ok(writes)
    }

    /// The `federal.facts` writes, formatted by node name.
    #[cfg(test)]
    fn federal_inputs(&mut self) -> Result<BTreeMap<String, String>, ShadowError> {
        Ok(format_writes(&self.federal_writes()?))
    }

    /// Whether a reported assumption's condition holds for this request;
    /// `supplied_fields` holds the state facts the caller supplied.
    fn reported(
        &mut self,
        condition: &ReportCondition,
        supplied_fields: &BTreeSet<String>,
    ) -> Result<bool, ShadowError> {
        Ok(match condition {
            ReportCondition::Always => true,
            ReportCondition::ForcedItemized => self.request.standard_or_itemized == "Itemized",
            ReportCondition::All(items) => {
                for item in items {
                    if !self.reported(item, supplied_fields)? {
                        return Ok(false);
                    }
                }
                true
            }
            ReportCondition::Any(items) => {
                for item in items {
                    if self.reported(item, supplied_fields)? {
                        return Ok(true);
                    }
                }
                false
            }
            ReportCondition::Not(inner) => !self.reported(inner, supplied_fields)?,
            ReportCondition::Nonzero(concept) => !exact_is_zero(&self.value(concept)?),
            ReportCondition::Positive(concept) => exact_is_positive(&self.value(concept)?),
            ReportCondition::Present(concept) => self.raw_present(concept),
            ReportCondition::StatePresent(field) => supplied_fields.contains(field),
            ReportCondition::StateTrue(field) => {
                self.request.state_facts.get(field).and_then(Value::as_bool) == Some(true)
            }
        })
    }
}

type FederalWrites = Vec<(String, NodeId, Exact)>;

fn format_writes(writes: &FederalWrites) -> BTreeMap<String, String> {
    writes
        .iter()
        .map(|(name, _, value)| (name.clone(), format_exact(value)))
        .collect()
}

fn natural_is_nonzero(value: &Value) -> bool {
    if let Some(b) = value.as_bool() {
        b
    } else if let Some(f) = value.as_f64() {
        f.is_finite() && f != 0.0
    } else {
        false
    }
}

fn eval_invariant_qty(
    qty: &ValidatedInvariantQuantity,
    node_ints: &HashMap<NodeId, i128>,
) -> Option<i128> {
    match qty {
        ValidatedInvariantQuantity::Integer(n) => Some(i128::from(*n)),
        ValidatedInvariantQuantity::Node(id) => Some(*node_ints.get(id).unwrap_or(&0)),
        ValidatedInvariantQuantity::Sum(terms) => {
            let mut acc: i128 = 0;
            for t in terms {
                acc = acc.checked_add(eval_invariant_qty(t, node_ints)?)?;
            }
            Some(acc)
        }
        ValidatedInvariantQuantity::Subtract(l, r) => {
            eval_invariant_qty(l, node_ints)?.checked_sub(eval_invariant_qty(r, node_ints)?)
        }
    }
}

fn prepare_form(
    graph: &ExactGraph,
    form: &ValidatedForm,
    status: FilingStatus,
    request: &ShadowRequest,
    lowering: &mut Lowering<'_>,
    federal_writes: FederalWrites,
) -> Result<ShadowOutput, ShadowError> {
    let federal_inputs = format_writes(&federal_writes);
    let meter = lowering.meter;
    // Reject any unknown state fact key.
    let known_fields: BTreeSet<&str> = form
        .state_facts
        .iter()
        .map(|sf| sf.field.as_str())
        .collect();
    for (k, v) in &request.state_facts {
        if v.is_null() {
            continue;
        }
        if !known_fields.contains(k.as_str()) {
            return Err(ShadowError::new(
                "unsupported_input",
                "prepare",
                format!("state_facts.{}.{}", form.jurisdiction, k),
                format!("Unknown state fact state_facts.{}.{}", form.jurisdiction, k),
            ));
        }
    }

    let mut normalized_inputs = BTreeMap::new();
    let mut presence_flags = BTreeMap::new();
    let mut bound_facts = BTreeMap::new();
    // The lowered federal values come first, so state line conventions read
    // the same normalized federal nodes Python's runtime holds.
    let mut runtime_inputs: HashMap<NodeId, Exact> = federal_writes
        .into_iter()
        .map(|(_, id, value)| (id, value))
        .collect();
    let mut node_ints: HashMap<NodeId, i128> = HashMap::new();
    let mut supplied_nodes: BTreeSet<NodeId> = BTreeSet::new();
    let mut supplied_fields: BTreeSet<String> = BTreeSet::new();
    let mut assumptions: BTreeSet<String> = lowering.federal_assumptions()?.into_iter().collect();

    // 1. State facts
    for sf in &form.state_facts {
        let field_path = format!("state_facts.{}.{}", form.jurisdiction, sf.field);
        let active_policy = sf.policies.iter().find(|p| p.status == status);
        let supplied_val = request.state_facts.get(&sf.field).filter(|v| !v.is_null());

        if let Some(raw_val) = supplied_val {
            if active_policy.is_none() {
                return Err(ShadowError::new(
                    "unsupported_input",
                    "prepare",
                    field_path,
                    format!(
                        "state_facts.{}.{} does not apply to filing status {}",
                        form.jurisdiction, sf.field, request.status
                    ),
                ));
            }
            let (exact, int_opt) = parse_exact_for_unit(
                &field_path,
                raw_val,
                sf.unit,
                sf.whole_dollars,
                sf.nonnegative_public_amount,
                meter,
            )?;
            let formatted = format_exact(&exact);
            normalized_inputs.insert(sf.node_name.clone(), formatted);
            runtime_inputs.insert(sf.node_id, exact);
            if let Some(i) = int_opt {
                node_ints.insert(sf.node_id, i);
            }
            supplied_nodes.insert(sf.node_id);
            supplied_fields.insert(sf.field.clone());

            if let Some(pres) = &sf.presence {
                presence_flags.insert(pres.node_name.clone(), "1".into());
                runtime_inputs.insert(pres.node_id, exact_from_i64(1, meter));
                node_ints.insert(pres.node_id, 1);
                supplied_nodes.insert(pres.node_id);
            }
            continue;
        }

        // Omitted state fact
        let Some(policy) = active_policy else {
            continue;
        };
        match policy.absence {
            Absence::Required => {
                return Err(ShadowError::new(
                    "required_fact",
                    "prepare",
                    field_path,
                    format!(
                        "{} {} returns need {}, which has no default",
                        form.jurisdiction, request.status, sf.field
                    ),
                ));
            }
            Absence::Baseline { value } => {
                let int_val = i128::from(value);
                node_ints.insert(sf.node_id, int_val);
                if matches!(policy.provenance, PolicyProvenance::Baseline { .. }) {
                    assumptions.insert(format!(
                        "{}.{}.baseline",
                        form.jurisdiction.to_ascii_lowercase(),
                        sf.field
                    ));
                }
            }
            Absence::Zero => {
                for cond in &sf.required_when {
                    if let ValidatedRequiredWhen::ByConcepts {
                        concepts,
                        unless_standard,
                        description,
                        ..
                    } = cond
                    {
                        if *unless_standard && request.standard_or_itemized == "Standard" {
                            continue;
                        }
                        let mut triggered = false;
                        for cid in concepts {
                            triggered |= if COMPONENT_PARTS.iter().any(|(id, _)| id == cid) {
                                request
                                    .naturals
                                    .get(lowering.field(cid))
                                    .is_some_and(natural_is_nonzero)
                            } else {
                                !exact_is_zero(&lowering.value(cid)?)
                            };
                        }
                        if triggered {
                            return Err(ShadowError::new(
                                "required_fact",
                                "prepare",
                                field_path,
                                description.clone(),
                            ));
                        }
                    }
                }
            }
        }
    }

    // 2. Bound facts (concept -> normalized or derived value -> form node)
    for bf in &form.bound_facts {
        if !bf.policies.iter().any(|p| p.status == status) {
            continue;
        }
        let exact = lowering.value(&bf.concept)?;
        if exact_is_zero(&exact) && !lowering.explicitly_supplied(&bf.concept) {
            continue;
        }
        let ratio = exact.wire();
        let int_opt = if ratio.d == "1" {
            ratio.n.parse::<i128>().ok()
        } else {
            None
        };
        if bf.whole_dollars && int_opt.is_none() {
            let field = lowering.field(&bf.concept);
            return Err(ShadowError::new(
                "unsupported_input",
                "prepare",
                field,
                format!("{field} requires whole dollars"),
            ));
        }
        let formatted = format_exact(&exact);
        bound_facts.insert(bf.node_name.clone(), formatted);
        runtime_inputs.insert(bf.node_id, exact);
        if let Some(i) = int_opt {
            node_ints.insert(bf.node_id, i);
        }
        supplied_nodes.insert(bf.node_id);
    }

    // 3. Manifest invariants (active for status, guarded by when_present & when_true)
    for inv in &form.invariants {
        if !inv.statuses.contains(&status) {
            continue;
        }
        if inv
            .when_present
            .iter()
            .any(|(_, id)| !supplied_nodes.contains(id))
        {
            continue;
        }
        if inv
            .when_true
            .iter()
            .any(|(_, id)| *node_ints.get(id).unwrap_or(&0) == 0)
        {
            continue;
        }
        for pred in &inv.predicates {
            let left = eval_invariant_qty(&pred.left, &node_ints);
            let right = eval_invariant_qty(&pred.right, &node_ints);
            if let (Some(l), Some(r)) = (left, right) {
                if !pred.op.compare(l, r) {
                    return Err(ShadowError::new(
                        "invariant_failed",
                        "prepare",
                        inv.id.clone(),
                        inv.message.clone(),
                    ));
                }
            }
        }
    }

    // 4. Manifest conventions (filing_status rules)
    for conv in &form.conventions {
        if conv.input == "filing_status"
            && conv.equals == request.status
            && !conv
                .unless_supplied
                .iter()
                .any(|f| supplied_fields.contains(f))
        {
            assumptions.insert(conv.id.clone());
        }
    }

    // 5. Assumptions reported from the request alone
    for reported in &form.reported_when {
        if lowering.reported(&reported.condition, &supplied_fields)? {
            assumptions.insert(reported.id.clone());
        }
    }

    // 6. Manifest line_conventions (evaluated on exact graph)
    if !form.line_conventions.is_empty() {
        let eval_meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
        let mut rt = Runtime::with_inputs(&graph.data, status, runtime_inputs, &eval_meter);
        for lc in &form.line_conventions {
            if lc.eitc_undetermined_only && request.eitc_determined {
                continue;
            }
            if let Some(id) = graph.data.node_id_by_name(&lc.node_name) {
                if let Ok(val) = rt.resolve(id) {
                    if exact_is_positive(&val) {
                        assumptions.insert(lc.id.clone());
                    }
                }
            }
        }
    }

    Ok(ShadowOutput {
        outcome: "ok".into(),
        normalized_inputs: Some(normalized_inputs),
        presence_flags: Some(presence_flags),
        bound_facts: Some(bound_facts),
        federal_inputs: Some(federal_inputs),
        assumptions: Some(assumptions.into_iter().collect()),
        error: None,
    })
}

fn check_request_limits(request: &ShadowRequest) -> Result<(), ShadowError> {
    if request.naturals.len() > MAX_MAP_ENTRIES
        || request.supplied_naturals.len() > MAX_MAP_ENTRIES
        || request.state_facts.len() > MAX_MAP_ENTRIES
    {
        return Err(ShadowError::new(
            "resource_limit",
            "prepare",
            "request",
            format!("Shadow request map exceeds limit of {MAX_MAP_ENTRIES} entries"),
        ));
    }
    let key_too_long = request
        .naturals
        .keys()
        .chain(request.supplied_naturals.iter())
        .chain(request.state_facts.keys())
        .any(|k| k.len() > MAX_KEY_LEN);
    if key_too_long || request.jurisdiction.len() > 16 || request.status.len() > 32 {
        return Err(ShadowError::new(
            "resource_limit",
            "prepare",
            "request",
            format!("Shadow request key exceeds limit of {MAX_KEY_LEN} bytes"),
        ));
    }
    Ok(())
}

pub(crate) fn shadow_prepare_request(request: &ShadowRequest) -> ShadowOutput {
    if let Err(err) = check_request_limits(request) {
        return ShadowOutput::err(err);
    }
    let status = match parse_status(&request.status) {
        Ok(s) => s,
        Err(e) => {
            return ShadowOutput::err(ShadowError::new(
                "unsupported_input",
                "prepare",
                "filing_status",
                e.to_string(),
            ));
        }
    };
    let (graph, manifest) = match authenticated_pair(request.year) {
        Ok(pair) => pair,
        Err(err) => return ShadowOutput::err(err),
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.set_work);
    let lowered = |request| -> Result<(Lowering<'_>, FederalWrites), ShadowError> {
        let mut lowering = Lowering::new(manifest, request, status, &meter)?;
        let writes = lowering.federal_writes()?;
        Ok((lowering, writes))
    };
    let federal_only = |request| -> Result<ShadowOutput, ShadowError> {
        let (mut lowering, writes) = lowered(request)?;
        Ok(ShadowOutput {
            outcome: "ok".into(),
            normalized_inputs: Some(BTreeMap::new()),
            presence_flags: Some(BTreeMap::new()),
            bound_facts: Some(BTreeMap::new()),
            federal_inputs: Some(format_writes(&writes)),
            assumptions: Some(lowering.federal_assumptions()?),
            error: None,
        })
    };

    if request.jurisdiction == "US" {
        if let Some((k, _)) = request.state_facts.iter().find(|(_, v)| !v.is_null()) {
            return ShadowOutput::err(ShadowError::new(
                "unsupported_input",
                "prepare",
                format!("state_facts.US.{k}"),
                "Federal-only return does not accept state_facts",
            ));
        }
        return match federal_only(request) {
            Ok(out) => out,
            Err(err) => ShadowOutput::err(err),
        };
    }

    if !manifest.is_admitted(&request.jurisdiction) {
        return ShadowOutput::err(ShadowError::new(
            "unsupported_return",
            "prepare",
            "state",
            format!(
                "Jurisdiction {} is excluded from admitted graph scope for {}",
                request.jurisdiction, request.year
            ),
        ));
    }

    let Some(form) = manifest.forms.get(&request.jurisdiction) else {
        // Admitted no-tax jurisdiction
        if let Some((k, _)) = request.state_facts.iter().find(|(_, v)| !v.is_null()) {
            return ShadowOutput::err(ShadowError::new(
                "unsupported_input",
                "prepare",
                format!("state_facts.{}.{k}", request.jurisdiction),
                format!(
                    "No-tax jurisdiction {} does not declare state_facts",
                    request.jurisdiction
                ),
            ));
        }
        return match federal_only(request) {
            Ok(out) => out,
            Err(err) => ShadowOutput::err(err),
        };
    };

    let result = lowered(request).and_then(|(mut lowering, writes)| {
        prepare_form(graph, form, status, request, &mut lowering, writes)
    });
    match result {
        Ok(out) => out,
        Err(err) => ShadowOutput::err(err),
    }
}

pub(crate) fn shadow_prepare_json(payload: &str) -> Result<String, String> {
    if payload.len() > MAX_REQUEST_BYTES {
        return Err(format!(
            "Shadow request exceeds transport limit ({} > {MAX_REQUEST_BYTES} bytes)",
            payload.len()
        ));
    }
    let request: ShadowRequest =
        serde_json::from_str(payload).map_err(|e| format!("Invalid shadow request JSON: {e}"))?;
    let out = shadow_prepare_request(&request);
    serde_json::to_string(&out).map_err(|e| format!("Failed to serialize shadow output: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn run(req: Value) -> ShadowOutput {
        let raw = shadow_prepare_json(&req.to_string()).expect("valid shadow request");
        serde_json::from_str(&raw).expect("valid shadow output")
    }

    #[test]
    fn oh_joint_boolean_omitted_false_true_and_inapplicable_status() {
        for year in [2024u16, 2025u16] {
            let omitted = run(json!({
                "year": year,
                "jurisdiction": "OH",
                "status": "Married/Joint",
                "naturals": {"w2_income": 100000}
            }));
            assert_eq!(omitted.outcome, "error");
            let err = omitted.error.unwrap();
            assert_eq!(err.kind, "required_fact");
            assert_eq!(err.stage, "prepare");
            assert_eq!(
                err.field.as_deref(),
                Some("state_facts.OH.spouses_both_have_qualifying_income")
            );

            let explicit_false = run(json!({
                "year": year,
                "jurisdiction": "OH",
                "status": "Married/Joint",
                "naturals": {"w2_income": 100000},
                "state_facts": {"spouses_both_have_qualifying_income": false}
            }));
            assert_eq!(explicit_false.outcome, "ok");
            assert_eq!(
                explicit_false
                    .normalized_inputs
                    .unwrap()
                    .get("oh_it1040_SpousesBothQualify"),
                Some(&"0".to_owned())
            );

            let active_true = run(json!({
                "year": year,
                "jurisdiction": "OH",
                "status": "Married/Joint",
                "naturals": {"w2_income": 100000},
                "state_facts": {"spouses_both_have_qualifying_income": true}
            }));
            assert_eq!(active_true.outcome, "ok");
            assert_eq!(
                active_true
                    .normalized_inputs
                    .unwrap()
                    .get("oh_it1040_SpousesBothQualify"),
                Some(&"1".to_owned())
            );

            let inapplicable = run(json!({
                "year": year,
                "jurisdiction": "OH",
                "status": "Single",
                "naturals": {"w2_income": 100000},
                "state_facts": {"spouses_both_have_qualifying_income": true}
            }));
            assert_eq!(inapplicable.outcome, "error");
            assert_eq!(inapplicable.error.unwrap().kind, "unsupported_input");
        }
    }

    #[test]
    fn in_required_county_omitted_zero_active_and_invariant_refusal() {
        for year in [2024u16, 2025u16] {
            let omitted = run(json!({
                "year": year,
                "jurisdiction": "IN",
                "status": "Single",
                "naturals": {"w2_income": 80000}
            }));
            assert_eq!(omitted.outcome, "error");
            assert_eq!(omitted.error.as_ref().unwrap().kind, "required_fact");
            assert_eq!(
                omitted.error.as_ref().unwrap().field.as_deref(),
                Some("state_facts.IN.county_code")
            );

            let zero = run(json!({
                "year": year,
                "jurisdiction": "IN",
                "status": "Single",
                "naturals": {"w2_income": 80000},
                "state_facts": {"county_code": 0}
            }));
            assert_eq!(zero.outcome, "ok");
            assert_eq!(
                zero.normalized_inputs.unwrap().get("in_it40_County"),
                Some(&"0".to_owned())
            );

            let active = run(json!({
                "year": year,
                "jurisdiction": "IN",
                "status": "Single",
                "naturals": {"w2_income": 80000},
                "state_facts": {"county_code": 29}
            }));
            assert_eq!(active.outcome, "ok");
            assert_eq!(
                active.normalized_inputs.unwrap().get("in_it40_County"),
                Some(&"29".to_owned())
            );

            // Invariant `in_county_code_on_chart` rejects 95 with zero state hardcoding.
            let invalid_code = run(json!({
                "year": year,
                "jurisdiction": "IN",
                "status": "Single",
                "naturals": {"w2_income": 80000},
                "state_facts": {"county_code": 95}
            }));
            assert_eq!(invalid_code.outcome, "error");
            let err = invalid_code.error.unwrap();
            assert_eq!(err.kind, "invariant_failed");
            assert_eq!(err.field.as_deref(), Some("in_county_code_on_chart"));
        }
    }

    #[test]
    fn ny_and_mi_manifest_driven_conventions_and_refusals() {
        for year in [2024u16, 2025u16] {
            let ny_mfs = run(json!({
                "year": year,
                "jurisdiction": "NY",
                "status": "Married/Sep",
                "naturals": {"w2_income": 90000}
            }));
            assert_eq!(ny_mfs.outcome, "ok");
            let assumptions = ny_mfs.assumptions.unwrap();
            assert!(
                assumptions.contains(&"ny.itemized_deductions.separate_spouse_consistent".into())
            );
            assert!(
                assumptions.contains(&"ny.household_credit.separate_spouse_not_supplied".into())
            );

            let mi_refusal = run(json!({
                "year": year,
                "jurisdiction": "MI",
                "status": "Single",
                "naturals": {"w2_income": 90000, "schedule_1_income": 500}
            }));
            assert_eq!(mi_refusal.outcome, "error");
            assert_eq!(mi_refusal.error.as_ref().unwrap().kind, "required_fact");
            assert_eq!(
                mi_refusal.error.as_ref().unwrap().field.as_deref(),
                Some("state_facts.MI.taxable_other_income")
            );
        }
    }

    fn lower_2025(
        derivation: Value,
        naturals: Value,
        status: &str,
        choice: &str,
    ) -> Result<BTreeMap<String, String>, ShadowError> {
        lower_2025_edited(
            |manifest| {
                let slot = manifest["derivations"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|d| d["id"] == "federal.deduction-choice")
                    .unwrap();
                slot["value"] = derivation;
            },
            naturals,
            status,
            choice,
        )
    }

    fn lower_2025_edited(
        edit: impl FnOnce(&mut Value),
        naturals: Value,
        status: &str,
        choice: &str,
    ) -> Result<BTreeMap<String, String>, ShadowError> {
        use crate::exact_limits::ExactLimits;
        use crate::fact_manifest::validate_manifest_against_graph;
        use crate::graph::Graph;
        use crate::shipped::shipped;
        use sha2::{Digest as _, Sha256};

        let (_, graph_json, manifest_json) = shipped(2025).expect("shipped 2025");
        let graph = Graph::from_json(graph_json).expect("graph");
        let sha: String = Sha256::digest(graph_json.as_bytes())
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect();
        let mut manifest: Value = serde_json::from_str(manifest_json).expect("manifest");
        edit(&mut manifest);
        let validated = validate_manifest_against_graph(&graph, &sha, &manifest.to_string())
            .expect("probe manifest validates");
        let request: ShadowRequest = serde_json::from_value(json!({
            "year": 2025,
            "jurisdiction": "US",
            "status": status,
            "standard_or_itemized": choice,
            "naturals": naturals,
        }))
        .unwrap();
        let limits = ExactLimits::default();
        let meter = WorkMeter::new(limits, limits.set_work);
        let status = parse_status(status).unwrap();
        let mut lowering = Lowering::new(&validated, &request, status, &meter)?;
        lowering.federal_inputs()
    }

    fn probe(derivation: Value, naturals: Value, status: &str) -> Option<String> {
        lower_2025(derivation, naturals, status, "Auto")
            .expect("probe lowers")
            .get("us_1040_DeductionChoice")
            .cloned()
    }

    #[test]
    fn a_nonnegative_concept_refuses_a_negative_amount_and_keeps_zero() {
        let lower = |naturals: Value| lower_2025_edited(|_| {}, naturals, "Single", "Auto");
        for field in [
            "tax_exempt_interest",
            "qbi_w2_wages",
            "state_and_local_taxes",
            "w2_income",
        ] {
            let err = lower(json!({ field: -1 })).expect_err("negative amount refuses");
            assert_eq!(
                (err.kind.as_str(), err.field.as_deref()),
                ("unsupported_input", Some(field))
            );
            assert!(
                err.message.contains("must be non-negative"),
                "{}",
                err.message
            );
            lower(json!({ field: 0 })).expect("zero lowers");
            lower(json!({ field: -0.0 })).expect("negative zero lowers");
        }
        lower(json!({"taxable_interest": -1})).expect("a net concept keeps its sign");
        lower(json!({"num_dependents": -1})).expect_err("a negative count refuses");
    }

    #[test]
    fn every_expression_form_evaluates_as_declared() {
        let some = |s: &str| Some(s.to_owned());
        assert_eq!(probe(json!({"integer": 7}), json!({}), "Single"), some("7"));
        assert_eq!(probe(json!({"integer": 0}), json!({}), "Single"), None);
        assert_eq!(
            probe(
                json!({"concept": "wages"}),
                json!({"w2_income": 1234.5}),
                "Single"
            ),
            some("2469/2")
        );
        assert_eq!(
            probe(json!({"concept": "wages"}), json!({}), "Single"),
            None
        );
        assert_eq!(
            probe(
                json!({"concept": "ordinary-dividends"}),
                json!({"qualified_dividends": 300, "ordinary_dividends": 100}),
                "Single"
            ),
            some("300"),
            "a concept reads its normalized value"
        );
        assert_eq!(
            probe(
                json!({"component": ["federal-itemized", "amt"]}),
                json!({"federal_itemized": {"regular_tax": 10, "amt": 4}}),
                "Single"
            ),
            some("4")
        );
        assert_eq!(
            probe(
                json!({"subtract": [{"integer": 3}, {"concept": "wages"}]}),
                json!({"w2_income": 10}),
                "Single"
            ),
            some("-7")
        );
        assert_eq!(
            probe(
                json!({"max": [{"integer": -2}, {"concept": "business-income"}, {"integer": 1}]}),
                json!({"self_employment_income": -5}),
                "Single"
            ),
            some("1")
        );
        let coalesce = json!({"coalesce": [{"concept": "ctc-dependent-count"}, {"integer": 9}]});
        assert_eq!(probe(coalesce.clone(), json!({}), "Single"), some("9"));
        assert_eq!(
            probe(
                coalesce.clone(),
                json!({"num_dependents": 1, "num_ctc_dependents": 0}),
                "Single"
            ),
            None,
            "a supplied zero is present"
        );
        assert_eq!(
            probe(
                coalesce,
                json!({"num_dependents": 2, "num_ctc_dependents": 2}),
                "Single"
            ),
            some("2")
        );
        let branch = |when: Value| json!({"if": {"when": when, "then": {"integer": 1}, "else": {"integer": 2}}});
        assert_eq!(
            probe(
                branch(json!({"present": "eitc-child-count"})),
                json!({"num_eitc_children": 0}),
                "Single"
            ),
            some("1")
        );
        assert_eq!(
            probe(
                branch(json!({"present": "eitc-child-count"})),
                json!({}),
                "Single"
            ),
            some("2")
        );
        assert_eq!(
            probe(
                branch(json!({"true": "eitc-eligibility"})),
                json!({"eitc_eligible": true}),
                "Single"
            ),
            some("1")
        );
        assert_eq!(
            probe(
                branch(json!({"true": "eitc-eligibility"})),
                json!({"eitc_eligible": false}),
                "Single"
            ),
            some("2")
        );
        assert_eq!(
            probe(
                branch(json!({"nonzero": {"concept": "wages"}})),
                json!({"w2_income": 0.01}),
                "Single"
            ),
            some("1")
        );
        assert_eq!(
            probe(
                branch(json!({"nonzero": {"concept": "wages"}})),
                json!({"w2_income": 0}),
                "Single"
            ),
            some("2")
        );
        assert_eq!(
            probe(
                branch(json!({"status_in": ["Married/Joint", "Widow(er)"]})),
                json!({}),
                "Widow(er)"
            ),
            some("1")
        );
        assert_eq!(
            probe(
                branch(json!({"status_in": ["Married/Joint"]})),
                json!({}),
                "Single"
            ),
            some("2")
        );
        assert_eq!(
            probe(
                branch(json!({"all": [{"status_in": ["Single"]}, {"present": "wages"}]})),
                json!({"w2_income": 1}),
                "Single"
            ),
            some("1")
        );
        assert_eq!(
            probe(
                branch(json!({"all": [{"status_in": ["Single"]}, {"present": "wages"}]})),
                json!({}),
                "Single"
            ),
            some("2")
        );
        assert_eq!(
            probe(
                branch(json!({"not": {"status_in": ["Single"]}})),
                json!({}),
                "Single"
            ),
            some("2")
        );
        assert_eq!(
            probe(
                branch(json!({"not": {"status_in": ["Single"]}})),
                json!({}),
                "Married/Sep"
            ),
            some("1")
        );

        let case = json!({"case": {"context": "standard_or_itemized", "values": {"Auto": 0, "Standard": -1, "Itemized": 1}}});
        for (choice, expected) in [
            ("Auto", None),
            ("Standard", some("-1")),
            ("Itemized", some("1")),
        ] {
            let lowered = lower_2025(case.clone(), json!({}), "Single", choice).unwrap();
            assert_eq!(lowered.get("us_1040_DeductionChoice").cloned(), expected);
        }
        let err = lower_2025(case, json!({}), "Single", "Sometimes").unwrap_err();
        assert_eq!(
            (err.kind.as_str(), err.field.as_deref().unwrap_or_default()),
            ("unsupported_input", "standard_or_itemized")
        );
    }

    #[test]
    fn federal_invariant_bounds_the_raw_counts_before_derivation() {
        let shipped = |naturals: Value| lower_2025_edited(|_| {}, naturals, "Single", "Auto");
        let refused = |result: Result<BTreeMap<String, String>, ShadowError>| {
            let err = result.expect_err("refused");
            (err.kind, err.stage, err.field)
        };
        let invalid = ("validation_error".to_owned(), "prepare".to_owned(), None);
        for naturals in [
            json!({"num_dependents": 1, "num_ctc_dependents": 2}),
            json!({"num_ctc_dependents": 1}),
            json!({"num_dependents": null, "num_ctc_dependents": 1}),
        ] {
            assert_eq!(refused(shipped(naturals.clone())), invalid, "{naturals}");
        }
        for naturals in [
            json!({"num_dependents": 2, "num_ctc_dependents": 2}),
            json!({"num_dependents": 2, "num_ctc_dependents": 0}),
            json!({"num_ctc_dependents": 0}),
            json!({"num_dependents": 3}),
            json!({"num_dependents": 3, "num_ctc_dependents": null}),
            json!({}),
        ] {
            assert!(shipped(naturals.clone()).is_ok(), "{naturals}");
        }

        // The manifest decides: reversing the declared predicate reverses the
        // verdict on the same request, and removing the guard lets the bound
        // apply to an omitted count.
        let reversed = |manifest: &mut Value| {
            let predicate = &mut manifest["federal"]["invariants"][0]["predicates"][0];
            let left = predicate["left"].clone();
            predicate["left"] = predicate["right"].clone();
            predicate["right"] = left;
        };
        let request = json!({"num_dependents": 2, "num_ctc_dependents": 1});
        assert!(shipped(request.clone()).is_ok());
        assert_eq!(
            refused(lower_2025_edited(reversed, request, "Single", "Auto")),
            invalid
        );
        let unguarded = |manifest: &mut Value| {
            let invariant = &mut manifest["federal"]["invariants"][0];
            invariant["when_present"] = json!([]);
            invariant["predicates"][0]["left"] = json!({"concept": "dependent-count"});
            invariant["predicates"][0]["right"] = json!({"concept": "ctc-dependent-count"});
        };
        assert_eq!(
            refused(lower_2025_edited(
                unguarded,
                json!({"num_dependents": 1}),
                "Single",
                "Auto"
            )),
            invalid
        );
        let other_status = |manifest: &mut Value| {
            manifest["federal"]["invariants"][0]["statuses"] = json!(["Married/Joint"]);
        };
        let request = json!({"num_dependents": 1, "num_ctc_dependents": 2});
        assert_eq!(
            refused(lower_2025_edited(other_status, request, "Single", "Auto")).0,
            "invariant_failed"
        );
    }

    #[test]
    fn federal_reported_when_reads_positive_values_and_raw_presence() {
        let f8959 = "federal.form_8959.line_1.w2_box_1_used_as_box_5";
        let ctc = "federal.schedule_8812.line_4.all_dependents_qualifying_children";
        for year in [2024u16, 2025u16] {
            for (jurisdiction, state_facts) in
                [("US", json!({})), ("WA", json!({})), ("NY", json!({}))]
            {
                let negative = run(json!({
                    "year": year, "jurisdiction": jurisdiction, "status": "Single",
                    "naturals": {"w2_income": -5000}, "supplied_naturals": ["w2_income"],
                    "state_facts": state_facts,
                }));
                assert_eq!(negative.outcome, "error", "a negative wage is refused");
                assert_eq!(
                    negative.error.as_ref().and_then(|e| e.field.as_deref()),
                    Some("w2_income")
                );
                for (naturals, expected) in [
                    (json!({"w2_income": 0}), vec![]),
                    (json!({"w2_income": 0.01}), vec![f8959]),
                    (json!({"w2_income": 40000}), vec![f8959]),
                    (json!({"num_dependents": 0}), vec![]),
                    (json!({"num_dependents": 2}), vec![ctc]),
                    (
                        json!({"num_dependents": 2, "num_ctc_dependents": null}),
                        vec![ctc],
                    ),
                    (
                        json!({"num_dependents": 2, "num_ctc_dependents": 0}),
                        vec![],
                    ),
                    (
                        json!({"num_dependents": 2, "num_ctc_dependents": 1}),
                        vec![],
                    ),
                    (
                        json!({"w2_income": 1, "num_dependents": 1}),
                        vec![f8959, ctc],
                    ),
                ] {
                    let supplied: Vec<String> = naturals
                        .as_object()
                        .unwrap()
                        .iter()
                        .filter(|(_, v)| !v.is_null())
                        .map(|(k, _)| k.clone())
                        .collect();
                    let out = run(json!({
                        "year": year, "jurisdiction": jurisdiction, "status": "Single",
                        "naturals": naturals, "supplied_naturals": supplied,
                        "state_facts": state_facts,
                    }));
                    assert_eq!(out.outcome, "ok", "{:?}", out.error);
                    let federal: Vec<String> = out
                        .assumptions
                        .unwrap()
                        .into_iter()
                        .filter(|id| id.starts_with("federal."))
                        .collect();
                    let mut expected: Vec<String> =
                        expected.iter().map(|s| (*s).to_owned()).collect();
                    expected.sort();
                    assert_eq!(federal, expected, "{year} {jurisdiction} {naturals}");
                }
            }
        }
    }

    #[test]
    fn the_positive_predicate_is_strict_on_signed_amounts() {
        let meter = WorkMeter::new(
            crate::exact_limits::ExactLimits::default(),
            crate::exact_limits::ExactLimits::default().set_work,
        );
        assert!(!exact_is_positive(&exact_from_i64(-5000, &meter)));
        assert!(!exact_is_positive(&exact_from_i64(0, &meter)));
        assert!(exact_is_positive(&exact_from_i64(1, &meter)));
    }

    #[test]
    fn invalid_derived_counts_refuse_with_the_derivation_id() {
        let err = lower_2025_edited(
            |manifest| manifest["federal"]["invariants"] = json!([]),
            json!({"num_dependents": 1, "num_ctc_dependents": 2}),
            "Married/Joint",
            "Auto",
        )
        .expect_err("negative");
        assert_eq!(err.kind, "invariant_failed");
        assert_eq!(err.field.as_deref(), Some("ctc-other-dependents"));

        use crate::fact_manifest::validate_manifest_against_graph;
        use crate::graph::Graph;
        use crate::shipped::shipped;
        let (_, graph_json, manifest_json) = shipped(2025).unwrap();
        let graph = Graph::from_json(graph_json).unwrap();
        let mut manifest: Value = serde_json::from_str(manifest_json).unwrap();
        let slot = manifest["derivations"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|d| d["id"] == "ctc-other-dependents")
            .unwrap();
        slot["value"] = json!({"concept": "business-income"});
        let sha = {
            use sha2::{Digest as _, Sha256};
            Sha256::digest(graph_json.as_bytes())
                .iter()
                .map(|b| format!("{b:02x}"))
                .collect::<String>()
        };
        let validated =
            validate_manifest_against_graph(&graph, &sha, &manifest.to_string()).unwrap();
        let limits = crate::exact_limits::ExactLimits::default();
        let meter = WorkMeter::new(limits, limits.set_work);
        for business in [json!(1.5), json!(-3)] {
            let request: ShadowRequest = serde_json::from_value(json!({
                "year": 2025, "jurisdiction": "US", "status": "Single",
                "naturals": {"self_employment_income": business},
            }))
            .unwrap();
            let err = Lowering::new(&validated, &request, FilingStatus::Single, &meter)
                .err()
                .expect("fractional or negative count refuses");
            assert_eq!(
                (err.kind.as_str(), err.field.as_deref().unwrap_or_default()),
                ("invariant_failed", "ctc-other-dependents")
            );
        }
    }

    #[test]
    fn invalid_derived_bools_refuse_with_the_derivation_id() {
        let err = lower_2025_edited(
            |manifest| {
                let slot = manifest["derivations"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|d| d["id"] == "eitc-eligible-determined")
                    .unwrap();
                slot["value"] = json!({"integer": 2});
            },
            json!({}),
            "Single",
            "Auto",
        )
        .expect_err("a Bool of 2 refuses");
        assert_eq!(
            (err.kind.as_str(), err.field.as_deref().unwrap_or_default()),
            ("invariant_failed", "eitc-eligible-determined")
        );
    }

    #[test]
    fn a_bool_normalization_reads_its_own_raw_value_and_readers_see_the_result() {
        let inverted = |manifest: &mut Value| {
            manifest["derivations"].as_array_mut().unwrap().push(json!({
                "id": "eitc-eligibility",
                "kind": "normalize",
                "unit": "Bool",
                "value": {"if": {
                    "when": {"true": "eitc-eligibility"},
                    "then": {"integer": 0},
                    "else": {"integer": 1}
                }}
            }));
        };
        for (eligible, expected) in [
            (None, Some("1")),
            (Some(false), Some("1")),
            (Some(true), None),
        ] {
            let mut naturals = json!({"num_eitc_children": 1});
            if let Some(eligible) = eligible {
                naturals["eitc_eligible"] = json!(eligible);
            }
            let fed = lower_2025_edited(inverted, naturals, "Single", "Auto")
                .expect("normalization lowers");
            assert_eq!(
                fed.get("us_schedule_eic_ELIGIBLE").map(String::as_str),
                expected,
                "eitc_eligible {eligible:?}"
            );
        }
    }

    #[test]
    fn federal_lowering_matches_the_shipped_mapping_on_known_returns() {
        for year in [2024u16, 2025u16] {
            let omitted = run(json!({
                "year": year, "jurisdiction": "US", "status": "Married/Joint",
                "naturals": {"w2_income": 100000, "num_dependents": 2}
            }));
            let fed = omitted.federal_inputs.unwrap();
            assert_eq!(fed.get("us_1040_L1a_wages"), Some(&"100000".to_owned()));
            assert_eq!(
                fed.get("us_form_8959_L1_medicare_wages"),
                Some(&"100000".to_owned())
            );
            assert_eq!(
                fed.get("us_form_8812_L1_num_qualifying_children"),
                Some(&"2".to_owned())
            );
            assert!(!fed.contains_key("us_form_8812_L3_num_other_dependents"));

            let dividends = run(json!({
                "year": year, "jurisdiction": "US", "status": "Single",
                "naturals": {"qualified_dividends": 500}
            }));
            let fed = dividends.federal_inputs.unwrap();
            assert_eq!(
                fed.get("us_1040_L3b_ordinary_dividends"),
                Some(&"500".to_owned())
            );
            assert_eq!(
                fed.get("us_form_8960_L2_ordinary_dividends"),
                Some(&"500".to_owned())
            );

            let override_attempt = run(json!({
                "year": year, "jurisdiction": "US", "status": "Single",
                "naturals": {"schedule_eic_eligible": true}
            }));
            assert_eq!(override_attempt.outcome, "error");
            assert_eq!(
                override_attempt.error.unwrap().field.as_deref(),
                Some("schedule_eic_eligible")
            );
        }
    }

    #[test]
    fn az_and_nc_bound_qualifying_children_read_the_derived_count() {
        for year in [2024u16, 2025u16] {
            for (jurisdiction, node) in [
                ("AZ", "az_140_Under17"),
                ("NC", "nc_d400_QualifyingChildren"),
            ] {
                let out = run(json!({
                    "year": year, "jurisdiction": jurisdiction, "status": "Married/Joint",
                    "naturals": {"w2_income": 90000, "num_dependents": 3, "num_ctc_dependents": 2},
                    "supplied_naturals": ["w2_income", "num_dependents", "num_ctc_dependents"]
                }));
                assert_eq!(out.outcome, "ok", "{jurisdiction} {year}: {:?}", out.error);
                assert_eq!(
                    out.bound_facts.unwrap().get(node),
                    Some(&"2".to_owned()),
                    "{jurisdiction} {year}"
                );
            }
        }
    }

    #[test]
    fn line_conventions_read_the_lowered_federal_inputs() {
        let housing = "in.schedule_2.lines_1_2.housing_deductions_not_claimed";
        let us_interest = "in.schedule_2.line_4.us_obligation_interest_taxed";
        for year in [2024u16, 2025u16] {
            for (naturals, expected) in [
                (
                    json!({"taxable_interest": 5000}),
                    vec![us_interest, housing],
                ),
                (json!({"qualified_dividends": 3000}), vec![housing]),
                (json!({}), vec![]),
            ] {
                let supplied: Vec<String> = naturals.as_object().unwrap().keys().cloned().collect();
                let out = run(json!({
                    "year": year, "jurisdiction": "IN", "status": "Single",
                    "naturals": naturals, "supplied_naturals": supplied,
                    "state_facts": {"county_code": 29}
                }));
                assert_eq!(out.outcome, "ok", "{year}: {:?}", out.error);
                let mut assumptions = out.assumptions.unwrap();
                assumptions.sort();
                let mut expected: Vec<String> = expected.into_iter().map(str::to_owned).collect();
                expected.sort();
                assert_eq!(assumptions, expected, "{year} {naturals}");
            }
        }
    }

    fn reported_ids(
        jurisdiction: &str,
        year: u16,
        naturals: Value,
        state_facts: Value,
    ) -> Vec<String> {
        let supplied: Vec<String> = naturals.as_object().unwrap().keys().cloned().collect();
        let manifest = &authenticated_pair(year).unwrap().1;
        let declared: BTreeSet<&str> = manifest.forms[jurisdiction]
            .reported_when
            .iter()
            .map(|r| r.id.as_str())
            .collect();
        let out = run(json!({
            "year": year, "jurisdiction": jurisdiction, "status": "Single",
            "naturals": naturals, "supplied_naturals": supplied, "state_facts": state_facts
        }));
        assert_eq!(out.outcome, "ok", "{jurisdiction} {year}: {:?}", out.error);
        out.assumptions
            .unwrap()
            .into_iter()
            .filter(|id| declared.contains(id.as_str()))
            .collect()
    }

    #[test]
    fn spouse_itemizing_only_reports_an_omitted_amount() {
        for year in [2024, 2025] {
            for state in ["AZ", "CA", "MS", "NC", "NY", "OR"] {
                let id = format!("{}.itemized_deductions.zero_assumed", state.to_lowercase());
                for (spouse, amount, expected) in [
                    (true, None, true),
                    (true, Some(0), false),
                    (false, None, false),
                ] {
                    let out = run(json!({
                        "year": year, "jurisdiction": state, "status": "Married/Sep",
                        "naturals": {"w2_income": 120000}, "supplied_naturals": ["w2_income"],
                        "state_facts": {"spouse_claims_itemized_deductions": spouse, "itemized_deductions": amount}
                    }));
                    assert_eq!(out.outcome, "ok", "{state} {year}: {:?}", out.error);
                    assert_eq!(
                        out.assumptions.unwrap().contains(&id),
                        expected,
                        "{state} {year}"
                    );
                }
            }
        }
    }

    #[test]
    fn forced_itemizing_distinguishes_missing_and_explicit_zero() {
        for year in [2024, 2025] {
            for (choice, facts, expected) in [
                ("Auto", json!({}), false),
                ("Standard", json!({}), false),
                ("Itemized", json!({}), true),
                ("Itemized", json!({"itemized_deductions": 0}), false),
            ] {
                let out = run(json!({
                    "year": year, "jurisdiction": "VA", "status": "Single",
                    "standard_or_itemized": choice, "state_facts": facts,
                    "naturals": {"w2_income": 120000}, "supplied_naturals": ["w2_income"]
                }));
                assert_eq!(out.outcome, "ok", "{year}: {:?}", out.error);
                assert_eq!(
                    out.assumptions
                        .unwrap()
                        .iter()
                        .any(|id| id == "va.itemized_deductions.zero_assumed"),
                    expected
                );
            }
        }
    }

    #[test]
    fn reported_when_reads_normalized_values_and_supplied_state_facts() {
        let ny_city = "ny.it201.city_resident_tax_not_included";
        let ny_414h = "ny.it201.line_21.no_414h_contributions";
        let mi_city = "mi.city_income_tax_not_included";
        let mi_interest = "mi.schedule_1.line_10.us_obligation_interest_taxed";
        let pa_wages = "pa.pa_40.line_1a.federal_wages";
        for year in [2024u16, 2025u16] {
            let cases: Vec<(&str, Value, Value, Vec<&str>)> = vec![
                ("NY", json!({}), json!({}), vec![ny_city]),
                (
                    "NY",
                    json!({"w2_income": 90000}),
                    json!({}),
                    vec![ny_city, ny_414h],
                ),
                (
                    "NY",
                    json!({"w2_income": 90000}),
                    json!({"public_employee_414h_contributions": 0}),
                    vec![ny_city],
                ),
                ("NY", json!({"w2_income": 0}), json!({}), vec![ny_city]),
                ("MI", json!({"w2_income": 90000}), json!({}), vec![mi_city]),
                (
                    "MI",
                    json!({"w2_income": 90000, "qualified_dividends": 500}),
                    json!({}),
                    vec![mi_city, mi_interest],
                ),
                (
                    "MI",
                    json!({"taxable_interest": 100}),
                    json!({}),
                    vec![mi_city, mi_interest],
                ),
                (
                    "MI",
                    json!({"taxable_interest": 100}),
                    json!({"subtractions": 0}),
                    vec![mi_city],
                ),
                (
                    "MI",
                    json!({"taxable_interest": 100}),
                    json!({"subtractions": null}),
                    vec![mi_city, mi_interest],
                ),
                ("PA", json!({"w2_income": 75000}), json!({}), vec![pa_wages]),
                (
                    "PA",
                    json!({"w2_income": 75000}),
                    json!({"state_wages": 0}),
                    vec![],
                ),
                ("PA", json!({"taxable_interest": 100}), json!({}), vec![]),
            ];
            for (jurisdiction, naturals, state_facts, expected) in cases {
                let mut expected: Vec<String> = expected.into_iter().map(str::to_owned).collect();
                expected.sort();
                assert_eq!(
                    reported_ids(jurisdiction, year, naturals.clone(), state_facts.clone()),
                    expected,
                    "{jurisdiction} {year} {naturals} {state_facts}"
                );
            }
        }
    }

    #[test]
    fn state_dividend_facts_read_ordinary_dividends_lifted_to_qualified() {
        for year in [2024u16, 2025u16] {
            for (jurisdiction, node) in [
                ("NJ", "nj_1040_L17_dividends"),
                ("PA", "pa_40_L3_dividend_income"),
                ("MS", "ms_80105_L44_dividend_income"),
            ] {
                for (naturals, supplied) in [
                    (
                        json!({"w2_income": 90000, "qualified_dividends": 500}),
                        json!(["w2_income", "qualified_dividends"]),
                    ),
                    (
                        json!({"w2_income": 90000, "ordinary_dividends": 100, "qualified_dividends": 500}),
                        json!(["w2_income", "ordinary_dividends", "qualified_dividends"]),
                    ),
                ] {
                    let out = run(json!({
                        "year": year, "jurisdiction": jurisdiction, "status": "Single",
                        "naturals": naturals, "supplied_naturals": supplied
                    }));
                    assert_eq!(out.outcome, "ok", "{jurisdiction} {year}: {:?}", out.error);
                    assert_eq!(
                        out.bound_facts.unwrap().get(node),
                        Some(&"500".to_owned()),
                        "{jurisdiction} {year} {naturals}"
                    );
                }
            }
        }
    }

    #[test]
    fn rejects_oversized_request_payload_and_maps() {
        let huge = " ".repeat(MAX_REQUEST_BYTES + 1);
        let err = shadow_prepare_json(&huge).expect_err("oversized payload must fail");
        assert!(err.contains("transport limit"));

        let mut big_naturals = serde_json::Map::new();
        for i in 0..=MAX_MAP_ENTRIES {
            big_naturals.insert(format!("k{i}"), json!(1));
        }
        let out = run(json!({
            "year": 2025,
            "jurisdiction": "NY",
            "status": "Single",
            "naturals": big_naturals
        }));
        assert_eq!(out.outcome, "error");
        assert_eq!(out.error.unwrap().kind, "resource_limit");
    }
}
