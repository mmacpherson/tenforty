//! Private shadow return preparation in Rust (tenforty-6j67.3).
//!
//! Driven strictly by the authenticated manifest + exact graph from
//! `crate::fact_manifest` with zero per-state or per-field hardcoding.
//! Exposed only to tests (and a private `_qa_shadow_prepare` test-support hook
//! under `feature = "python"`). Python still decides every public result.

use crate::canonical_float::canonical_f64_decimal;
use crate::eval::Runtime;
use crate::exact_graph::ExactGraph;
use crate::exact_limits::WorkMeter;
use crate::exact_number::Exact;
use crate::fact::{Absence, FactUnit, INTEGER_LIMIT};
use crate::fact_manifest::{
    load_authenticated_pair, parse_status, PolicyProvenance, ValidatedForm,
    ValidatedInvariantQuantity, ValidatedManifest, ValidatedRequiredWhen,
};
use crate::graph::{FilingStatus, NodeId};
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
    pub(crate) field: String,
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
            field: field.into(),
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
    manifest: &ValidatedManifest,
    form: &ValidatedForm,
    status: FilingStatus,
    request: &ShadowRequest,
    meter: &WorkMeter,
) -> Result<ShadowOutput, ShadowError> {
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
    let mut runtime_inputs: HashMap<NodeId, Exact> = HashMap::new();
    let mut node_ints: HashMap<NodeId, i128> = HashMap::new();
    let mut supplied_nodes: BTreeSet<NodeId> = BTreeSet::new();
    let mut supplied_fields: BTreeSet<String> = BTreeSet::new();
    let mut assumptions: BTreeSet<String> = BTreeSet::new();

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
                        let triggered = concepts.iter().any(|cid| {
                            manifest
                                .concepts
                                .get(cid)
                                .and_then(|c| request.naturals.get(&c.field))
                                .is_some_and(natural_is_nonzero)
                        });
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

    // 2. Bound facts (concept -> natural -> form node)
    for bf in &form.bound_facts {
        if !bf.policies.iter().any(|p| p.status == status) {
            continue;
        }
        let Some(concept_meta) = manifest.concepts.get(&bf.concept) else {
            continue;
        };
        let Some(raw_val) = request.naturals.get(&concept_meta.field) else {
            continue;
        };
        if raw_val.is_null() {
            continue;
        }
        let explicitly_supplied = request.supplied_naturals.contains(&concept_meta.field);
        if !natural_is_nonzero(raw_val) && !explicitly_supplied {
            continue;
        }
        let (exact, int_opt) = parse_exact_for_unit(
            &concept_meta.field,
            raw_val,
            bf.unit,
            bf.whole_dollars,
            false,
            meter,
        )?;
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

    // 5. Manifest line_conventions (evaluated on exact graph)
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
        federal_inputs: Some(BTreeMap::new()),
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

    if request.jurisdiction == "US" {
        if let Some((k, _)) = request.state_facts.iter().find(|(_, v)| !v.is_null()) {
            return ShadowOutput::err(ShadowError::new(
                "unsupported_input",
                "prepare",
                format!("state_facts.US.{k}"),
                "Federal-only return does not accept state_facts",
            ));
        }
        return ShadowOutput {
            outcome: "ok".into(),
            normalized_inputs: Some(BTreeMap::new()),
            presence_flags: Some(BTreeMap::new()),
            bound_facts: Some(BTreeMap::new()),
            federal_inputs: Some(BTreeMap::new()),
            assumptions: Some(Vec::new()),
            error: None,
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
        return ShadowOutput {
            outcome: "ok".into(),
            normalized_inputs: Some(BTreeMap::new()),
            presence_flags: Some(BTreeMap::new()),
            bound_facts: Some(BTreeMap::new()),
            federal_inputs: Some(BTreeMap::new()),
            assumptions: Some(Vec::new()),
            error: None,
        };
    };

    match prepare_form(graph, manifest, form, status, request, &meter) {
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
                err.field,
                "state_facts.OH.spouses_both_have_qualifying_income"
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
                omitted.error.as_ref().unwrap().field,
                "state_facts.IN.county_code"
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
            assert_eq!(err.field, "in_county_code_on_chart");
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
                mi_refusal.error.as_ref().unwrap().field,
                "state_facts.MI.taxable_other_income"
            );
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
