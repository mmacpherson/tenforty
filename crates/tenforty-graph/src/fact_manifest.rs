//! Private typed manifest + graph fact reader and validator (tenforty-6j67.2).
//!
//! Validates the Haskell-emitted manifest JSON against its paired tax graph,
//! reusing `crate::fact` (`FactUnit`, `Absence`), `crate::graph` (`FilingStatus`,
//! `Graph`, `NodeId`, `Op`), `ExactGraph`, and `crate::shipped::shipped`.
//!
//! This module is private and test-driven; it does not change any on-disk
//! schema, public API, routing, or evaluator behavior.

use crate::exact_graph::ExactGraph;
use crate::exact_limits::ExactLimits;
use crate::fact::{Absence, FactSpec, FactUnit};
use crate::graph::{FilingStatus, Graph, NodeId, Op};
use crate::shipped::shipped;
use serde::Deserialize;
use std::collections::{BTreeMap, HashMap, HashSet};
use thiserror::Error;

const EXPECTED_MANIFEST_VERSION: u32 = 2;
const EXPECTED_PREDICATE_DOMAIN: &str = "integer_within_binary64_safe_range";
const MAX_MANIFEST_BYTES: usize = 4 * 1024 * 1024;

/// Jurisdictions with a declared state form admitted to graph scope in 2024–2025.
/// Mirrors `src/tenforty/graph_scope.py` (`IN_SCOPE` minus `NO_INCOME_TAX_STATES`).
const ADMITTED_FORM_JURISDICTIONS: &[&str] = &[
    "AZ", "CA", "IL", "IN", "MA", "ME", "MI", "MS", "NC", "NJ", "NY", "OH", "OR", "PA", "VA",
];

/// Jurisdictions with no individual income tax admitted to graph scope in 2024–2025.
const ADMITTED_NO_TAX_JURISDICTIONS: &[&str] = &["AK", "FL", "NV", "SD", "TN", "TX", "WA", "WY"];

#[derive(Debug, Error)]
pub(crate) enum ManifestError {
    #[error("unauthenticated or unsupported shipped year {0}")]
    UnsupportedYear(u16),
    #[error("graph bytes do not match authenticated shipped artifact for year {0}")]
    GraphAuthenticationFailed(u16),
    #[error("manifest bytes do not match authenticated shipped artifact for year {0}")]
    ManifestAuthenticationFailed(u16),
    #[error("manifest exceeds byte limit ({len} > {MAX_MANIFEST_BYTES})")]
    ManifestTooLarge { len: usize },
    #[error("failed to load exact graph: {0}")]
    GraphLoad(String),
    #[error("invalid manifest JSON: {0}")]
    InvalidJson(#[from] serde_json::Error),
    #[error("metadata mismatch: {0}")]
    MetadataMismatch(String),
    #[error("duplicate declaration: {0}")]
    Duplicate(String),
    #[error("invalid binding or reference: {0}")]
    InvalidReference(String),
    #[error("unit or domain mismatch: {0}")]
    UnitMismatch(String),
    #[error("invalid status or policy: {0}")]
    PolicyError(String),
    #[error("invalid presence binding: {0}")]
    PresenceError(String),
    #[error("invalid condition: {0}")]
    ConditionError(String),
}

// ---------------------------------------------------------------------------
// Raw deserialized schema (strict on fact/policy/condition/output/inventory)
// ---------------------------------------------------------------------------

#[derive(Deserialize)]
struct RawManifest {
    manifest_version: u32,
    schema_version: u32,
    graph_sha256: String,
    year: u16,
    predicate_value_domain: String,
    concepts: Vec<RawConcept>,
    forms: Vec<RawForm>,
    inventory: Vec<RawInventory>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawConcept {
    id: String,
    field: String,
    #[allow(dead_code)]
    unit: String,
    #[allow(dead_code)]
    ownership: String,
    #[allow(dead_code)]
    meaning: String,
    #[allow(dead_code)]
    aliases: Vec<String>,
}

#[derive(Deserialize)]
struct RawForm {
    form: String,
    jurisdiction: String,
    facts: Vec<RawFact>,
    outputs: Vec<RawOutput>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawOutput {
    field: String,
    node: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum RawFactKind {
    Raw,
    Bound,
    State,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Deserialize)]
pub(crate) enum FactSurface {
    Browser,
    Python,
    Raw,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawFact {
    kind: RawFactKind,
    node: String,
    unit: FactUnit,
    surfaces: Vec<FactSurface>,
    policies: Vec<RawPolicy>,
    whole_dollars: bool,
    description: String,
    #[allow(dead_code)]
    source: serde_json::Value,
    #[serde(default)]
    field: Option<String>,
    #[serde(default)]
    concept: Option<String>,
    #[serde(default)]
    nonnegative_public_amount: Option<bool>,
    #[serde(default)]
    presence_node: Option<String>,
    #[serde(default)]
    required_when: Vec<RawRequiredWhen>,
    #[serde(default)]
    planning_required_when: Vec<RawPlanningRequiredWhen>,
}

#[derive(Deserialize)]
struct RawPolicy {
    status: String,
    #[serde(flatten)]
    rule: RawPolicyRule,
}

#[derive(Deserialize)]
#[serde(tag = "absence", rename_all = "snake_case", deny_unknown_fields)]
enum RawPolicyRule {
    Zero,
    Required,
    Baseline {
        value: bool,
        citation: String,
    },
    SilentBaseline {
        value: bool,
        citation: String,
        uncommon_because: String,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawRequiredWhen {
    id: String,
    concepts: Vec<String>,
    unless_standard: bool,
    description: String,
    #[serde(default)]
    statuses: Option<Vec<String>>,
    #[serde(default)]
    line: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawPlanningRequiredWhen {
    id: String,
    statuses: Vec<String>,
    line: String,
    exempt_outputs: Vec<String>,
    description: String,
}

#[derive(Deserialize)]
struct RawInventory {
    form: String,
    #[serde(default)]
    no_individual_income_tax: Vec<RawNoTaxDecl>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawNoTaxDecl {
    statement: String,
    node: String,
}

// ---------------------------------------------------------------------------
// Validated, typed in-memory representation
// ---------------------------------------------------------------------------

/// UI/disclosure provenance retained separately from numeric graph `Absence`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PolicyProvenance {
    Zero,
    Required,
    Baseline {
        value: bool,
        citation: String,
    },
    SilentBaseline {
        value: bool,
        citation: String,
        uncommon_because: String,
    },
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedPolicy {
    pub(crate) status: FilingStatus,
    pub(crate) absence: Absence,
    pub(crate) provenance: PolicyProvenance,
}

#[derive(Debug, Clone)]
pub(crate) enum ValidatedRequiredWhen {
    ByConcepts {
        id: String,
        concepts: Vec<String>,
        unless_standard: bool,
        description: String,
    },
    ByLine {
        id: String,
        statuses: Vec<FilingStatus>,
        line_name: String,
        line_node: NodeId,
        description: String,
    },
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedPlanningRequiredWhen {
    pub(crate) id: String,
    pub(crate) statuses: Vec<FilingStatus>,
    pub(crate) line_name: String,
    pub(crate) line_node: NodeId,
    pub(crate) exempt_outputs: Vec<(String, NodeId)>,
    pub(crate) description: String,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedPresence {
    pub(crate) node_name: String,
    pub(crate) node_id: NodeId,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedStateFact {
    pub(crate) field: String,
    pub(crate) node_name: String,
    pub(crate) node_id: NodeId,
    pub(crate) unit: FactUnit,
    pub(crate) whole_dollars: bool,
    pub(crate) nonnegative_public_amount: bool,
    pub(crate) surfaces: Vec<FactSurface>,
    pub(crate) policies: Vec<ValidatedPolicy>,
    pub(crate) presence: Option<ValidatedPresence>,
    pub(crate) required_when: Vec<ValidatedRequiredWhen>,
    pub(crate) planning_required_when: Vec<ValidatedPlanningRequiredWhen>,
    pub(crate) description: String,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedBoundFact {
    pub(crate) concept: String,
    pub(crate) node_name: String,
    pub(crate) node_id: NodeId,
    pub(crate) unit: FactUnit,
    pub(crate) whole_dollars: bool,
    pub(crate) policies: Vec<ValidatedPolicy>,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedRawFact {
    pub(crate) node_name: String,
    pub(crate) node_id: NodeId,
    pub(crate) unit: FactUnit,
    pub(crate) whole_dollars: bool,
    pub(crate) policies: Vec<ValidatedPolicy>,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedForm {
    pub(crate) form: String,
    pub(crate) jurisdiction: String,
    pub(crate) admitted: bool,
    pub(crate) state_facts: Vec<ValidatedStateFact>,
    pub(crate) bound_facts: Vec<ValidatedBoundFact>,
    pub(crate) raw_facts: Vec<ValidatedRawFact>,
    pub(crate) outputs: BTreeMap<String, (String, NodeId)>,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedNoTax {
    pub(crate) jurisdiction: String,
    pub(crate) form: String,
    pub(crate) admitted: bool,
    pub(crate) lines: Vec<(String, NodeId, String)>,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedManifest {
    pub(crate) year: u16,
    pub(crate) schema_version: u32,
    pub(crate) graph_sha256: String,
    pub(crate) concepts: BTreeMap<String, String>,
    pub(crate) forms: BTreeMap<String, ValidatedForm>,
    pub(crate) no_tax: BTreeMap<String, ValidatedNoTax>,
}

impl ValidatedManifest {
    pub(crate) fn is_admitted(&self, jurisdiction: &str) -> bool {
        self.forms.get(jurisdiction).is_some_and(|f| f.admitted)
            || self.no_tax.get(jurisdiction).is_some_and(|n| n.admitted)
    }

    pub(crate) fn admitted_forms(&self) -> impl Iterator<Item = &ValidatedForm> {
        self.forms.values().filter(|f| f.admitted)
    }

    pub(crate) fn excluded_forms(&self) -> impl Iterator<Item = &ValidatedForm> {
        self.forms.values().filter(|f| !f.admitted)
    }

    pub(crate) fn admitted_no_tax(&self) -> impl Iterator<Item = &ValidatedNoTax> {
        self.no_tax.values().filter(|n| n.admitted)
    }
}

// ---------------------------------------------------------------------------
// Validation helpers
// ---------------------------------------------------------------------------

fn parse_status(label: &str) -> Result<FilingStatus, ManifestError> {
    match label {
        "Single" => Ok(FilingStatus::Single),
        "Married/Joint" => Ok(FilingStatus::MarriedJoint),
        "Married/Sep" => Ok(FilingStatus::MarriedSeparate),
        "Head_of_House" => Ok(FilingStatus::HeadOfHousehold),
        "Widow(er)" => Ok(FilingStatus::QualifyingWidow),
        other => Err(ManifestError::PolicyError(format!(
            "unknown filing status label {other:?}"
        ))),
    }
}

fn absence_eq(a: Absence, b: Absence) -> bool {
    match (a, b) {
        (Absence::Zero, Absence::Zero) | (Absence::Required, Absence::Required) => true,
        (Absence::Baseline { value: va }, Absence::Baseline { value: vb }) => va == vb,
        (Absence::Zero, _) | (Absence::Required, _) | (Absence::Baseline { .. }, _) => false,
    }
}

fn project_policy_rule(rule: RawPolicyRule) -> Result<(Absence, PolicyProvenance), ManifestError> {
    match rule {
        RawPolicyRule::Zero => Ok((Absence::Zero, PolicyProvenance::Zero)),
        RawPolicyRule::Required => Ok((Absence::Required, PolicyProvenance::Required)),
        RawPolicyRule::Baseline { value, citation } => {
            if citation.trim().is_empty() {
                return Err(ManifestError::PolicyError(
                    "baseline policy requires non-empty citation".into(),
                ));
            }
            Ok((
                Absence::Baseline { value },
                PolicyProvenance::Baseline { value, citation },
            ))
        }
        RawPolicyRule::SilentBaseline {
            value,
            citation,
            uncommon_because,
        } => {
            if citation.trim().is_empty() || uncommon_because.trim().is_empty() {
                return Err(ManifestError::PolicyError(
                    "silent_baseline policy requires non-empty citation and uncommon_because"
                        .into(),
                ));
            }
            Ok((
                Absence::Baseline { value },
                PolicyProvenance::SilentBaseline {
                    value,
                    citation,
                    uncommon_because,
                },
            ))
        }
    }
}

fn is_valid_sha256_hex(s: &str) -> bool {
    s.len() == 64
        && s.bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn is_valid_jurisdiction(s: &str) -> bool {
    s.len() == 2 && s.bytes().all(|b| b.is_ascii_uppercase())
}

fn check_owned_by_form(form_name: &str, node_name: &str) -> Result<(), ManifestError> {
    if node_name
        .strip_prefix(form_name)
        .is_some_and(|rest| rest.starts_with('_'))
    {
        Ok(())
    } else {
        Err(ManifestError::InvalidReference(format!(
            "node {node_name:?} is not owned by form {form_name:?}"
        )))
    }
}

fn resolve_graph_node<S, T>(
    graph: &Graph<S, T>,
    form_name: &str,
    node_name: &str,
) -> Result<NodeId, ManifestError> {
    check_owned_by_form(form_name, node_name)?;
    let node = graph.node_by_name(node_name).ok_or_else(|| {
        ManifestError::InvalidReference(format!("node {node_name:?} not found in graph"))
    })?;
    Ok(node.id)
}

fn resolve_fact_spec<'g, S, T>(
    graph: &'g Graph<S, T>,
    form_name: &str,
    node_name: &str,
) -> Result<(NodeId, &'g FactSpec), ManifestError> {
    check_owned_by_form(form_name, node_name)?;
    let node = graph.node_by_name(node_name).ok_or_else(|| {
        ManifestError::InvalidReference(format!("fact node {node_name:?} not found in graph"))
    })?;
    match &node.op {
        Op::Fact { spec } => Ok((node.id, spec)),
        _ => Err(ManifestError::InvalidReference(format!(
            "node {node_name:?} is not a writable Op::Fact"
        ))),
    }
}

fn validate_policies(
    node_name: &str,
    raw_policies: Vec<RawPolicy>,
    spec: &FactSpec,
) -> Result<(Vec<ValidatedPolicy>, HashSet<FilingStatus>), ManifestError> {
    if raw_policies.is_empty() {
        return Err(ManifestError::PolicyError(format!(
            "fact {node_name:?} has no status policies"
        )));
    }
    let mut graph_statuses = HashSet::with_capacity(spec.policies.len());
    for gp in &spec.policies {
        if !graph_statuses.insert(gp.status) {
            return Err(ManifestError::Duplicate(format!(
                "duplicate status {:?} in graph FactSpec for {node_name:?}",
                gp.status
            )));
        }
    }

    let mut seen_statuses = HashSet::with_capacity(raw_policies.len());
    let mut validated = Vec::with_capacity(raw_policies.len());
    for rp in raw_policies {
        let status = parse_status(&rp.status)?;
        if !seen_statuses.insert(status) {
            return Err(ManifestError::Duplicate(format!(
                "duplicate status {:?} in manifest policies for {node_name:?}",
                status
            )));
        }
        let (absence, provenance) = project_policy_rule(rp.rule)?;
        let graph_policy = spec
            .policies
            .iter()
            .find(|gp| gp.status == status)
            .ok_or_else(|| {
                ManifestError::PolicyError(format!(
                    "manifest status {:?} is inactive in graph FactSpec for {node_name:?}",
                    status
                ))
            })?;
        if !absence_eq(graph_policy.absence, absence) {
            return Err(ManifestError::PolicyError(format!(
                "projected absence {:?} disagrees with graph {:?} for {node_name:?} ({:?})",
                absence, graph_policy.absence, status
            )));
        }
        validated.push(ValidatedPolicy {
            status,
            absence,
            provenance,
        });
    }

    if seen_statuses != graph_statuses {
        return Err(ManifestError::PolicyError(format!(
            "manifest status set does not match graph FactSpec status set for {node_name:?}"
        )));
    }

    Ok((validated, seen_statuses))
}

fn parse_status_subset(
    context: &str,
    labels: &[String],
    active_statuses: &HashSet<FilingStatus>,
) -> Result<Vec<FilingStatus>, ManifestError> {
    if labels.is_empty() {
        return Err(ManifestError::ConditionError(format!(
            "{context}: statuses list must not be empty"
        )));
    }
    let mut seen = HashSet::with_capacity(labels.len());
    let mut out = Vec::with_capacity(labels.len());
    for label in labels {
        let status = parse_status(label)?;
        if !seen.insert(status) {
            return Err(ManifestError::Duplicate(format!(
                "{context}: duplicate status {:?}",
                status
            )));
        }
        if !active_statuses.contains(&status) {
            return Err(ManifestError::ConditionError(format!(
                "{context}: status {:?} is not active on owning fact",
                status
            )));
        }
        out.push(status);
    }
    Ok(out)
}

// ---------------------------------------------------------------------------
// Public-in-crate entry points
// ---------------------------------------------------------------------------

/// Authenticate `(year, graph_json, manifest_json)` against bundled shipped
/// artifacts, load the exact graph under `ExactLimits::default()`, and validate
/// the typed manifest against the loaded graph.
pub(crate) fn load_authenticated(
    year: u16,
    graph_json: &str,
    manifest_json: &str,
) -> Result<ValidatedManifest, ManifestError> {
    let Some((_, expected_graph, expected_manifest)) = shipped(year) else {
        return Err(ManifestError::UnsupportedYear(year));
    };
    if graph_json != expected_graph {
        return Err(ManifestError::GraphAuthenticationFailed(year));
    }
    if manifest_json != expected_manifest {
        return Err(ManifestError::ManifestAuthenticationFailed(year));
    }
    if manifest_json.len() > MAX_MANIFEST_BYTES {
        return Err(ManifestError::ManifestTooLarge {
            len: manifest_json.len(),
        });
    }
    let exact = ExactGraph::load(graph_json, ExactLimits::default())
        .map_err(|e| ManifestError::GraphLoad(format!("{e:?}")))?;
    validate_manifest_against_graph(&exact.data, manifest_json)
}

/// Parse and validate `manifest_json` against `graph`.
pub(crate) fn validate_manifest_against_graph<S, T>(
    graph: &Graph<S, T>,
    manifest_json: &str,
) -> Result<ValidatedManifest, ManifestError> {
    if manifest_json.len() > MAX_MANIFEST_BYTES {
        return Err(ManifestError::ManifestTooLarge {
            len: manifest_json.len(),
        });
    }
    let raw: RawManifest = serde_json::from_str(manifest_json)?;
    let meta = graph
        .meta
        .as_ref()
        .ok_or_else(|| ManifestError::MetadataMismatch("graph is missing meta block".into()))?;

    if raw.manifest_version != EXPECTED_MANIFEST_VERSION {
        return Err(ManifestError::MetadataMismatch(format!(
            "manifest_version {} != {EXPECTED_MANIFEST_VERSION}",
            raw.manifest_version
        )));
    }
    if Some(raw.schema_version) != meta.schema_version {
        return Err(ManifestError::MetadataMismatch(format!(
            "schema_version {} != graph {:?}",
            raw.schema_version, meta.schema_version
        )));
    }
    if Some(raw.year) != meta.year {
        return Err(ManifestError::MetadataMismatch(format!(
            "year {} != graph {:?}",
            raw.year, meta.year
        )));
    }
    if raw.predicate_value_domain != EXPECTED_PREDICATE_DOMAIN {
        return Err(ManifestError::MetadataMismatch(format!(
            "unexpected predicate_value_domain {:?}",
            raw.predicate_value_domain
        )));
    }
    if !is_valid_sha256_hex(&raw.graph_sha256) {
        return Err(ManifestError::MetadataMismatch(format!(
            "invalid graph_sha256 digest {:?}",
            raw.graph_sha256
        )));
    }

    let mut concepts = BTreeMap::new();
    let mut seen_concept_fields = HashSet::new();
    for concept in raw.concepts {
        if concept.id.trim().is_empty() || concept.field.trim().is_empty() {
            return Err(ManifestError::InvalidReference(
                "concept id and field must be non-empty".into(),
            ));
        }
        if concepts
            .insert(concept.id.clone(), concept.field.clone())
            .is_some()
        {
            return Err(ManifestError::Duplicate(format!(
                "duplicate concept id {:?}",
                concept.id
            )));
        }
        if !seen_concept_fields.insert(concept.field.clone()) {
            return Err(ManifestError::Duplicate(format!(
                "duplicate concept field {:?}",
                concept.field
            )));
        }
    }

    let admitted_form_set: HashSet<&str> = ADMITTED_FORM_JURISDICTIONS.iter().copied().collect();
    let admitted_no_tax_set: HashSet<&str> =
        ADMITTED_NO_TAX_JURISDICTIONS.iter().copied().collect();

    let mut forms = BTreeMap::new();
    let mut seen_form_ids = HashSet::new();
    let mut global_fact_nodes: HashMap<String, RawFactKind> = HashMap::new();
    let mut global_state_fields: HashSet<(String, String)> = HashSet::new();
    let mut global_presence_nodes: HashSet<String> = HashSet::new();

    for raw_form in raw.forms {
        if !is_valid_jurisdiction(&raw_form.jurisdiction) {
            return Err(ManifestError::MetadataMismatch(format!(
                "invalid jurisdiction {:?}",
                raw_form.jurisdiction
            )));
        }
        if !seen_form_ids.insert(raw_form.form.clone()) {
            return Err(ManifestError::Duplicate(format!(
                "duplicate form id {:?}",
                raw_form.form
            )));
        }
        if forms.contains_key(&raw_form.jurisdiction) {
            return Err(ManifestError::Duplicate(format!(
                "duplicate jurisdiction {:?}",
                raw_form.jurisdiction
            )));
        }

        // First pass: register every fact node in this form so presence_node checks
        // can verify that a presence node is a declared `raw` fact (never `state`/`bound`)
        // and no two facts anywhere in the manifest bind to the same graph node.
        let mut form_raw_fact_nodes: HashSet<String> = HashSet::new();
        for rf in &raw_form.facts {
            if let Some(prev_kind) = global_fact_nodes.insert(rf.node.clone(), rf.kind) {
                return Err(ManifestError::Duplicate(format!(
                    "duplicate fact target node {:?} (previous {:?}, new {:?})",
                    rf.node, prev_kind, rf.kind
                )));
            }
            if rf.kind == RawFactKind::Raw {
                form_raw_fact_nodes.insert(rf.node.clone());
            }
        }

        let mut form_bound_concepts: HashSet<String> = HashSet::new();
        let mut state_facts = Vec::new();
        let mut bound_facts = Vec::new();
        let mut raw_facts = Vec::new();

        for rf in raw_form.facts {
            if rf.surfaces.is_empty() {
                return Err(ManifestError::MetadataMismatch(format!(
                    "fact {:?} must declare at least one surface",
                    rf.node
                )));
            }
            let mut seen_surfaces = HashSet::new();
            for s in &rf.surfaces {
                if !seen_surfaces.insert(*s) {
                    return Err(ManifestError::Duplicate(format!(
                        "duplicate surface {:?} on fact {:?}",
                        s, rf.node
                    )));
                }
            }

            let (node_id, spec) = resolve_fact_spec(graph, &raw_form.form, &rf.node)?;
            if rf.unit != spec.unit || rf.whole_dollars != spec.whole_dollars {
                return Err(ManifestError::UnitMismatch(format!(
                    "fact {:?}: manifest ({:?}, whole_dollars={}) != graph ({:?}, whole_dollars={})",
                    rf.node, rf.unit, rf.whole_dollars, spec.unit, spec.whole_dollars
                )));
            }
            if rf.unit == FactUnit::Bool && rf.whole_dollars {
                return Err(ManifestError::UnitMismatch(format!(
                    "bool fact {:?} cannot set whole_dollars=true",
                    rf.node
                )));
            }
            let (policies, active_statuses) = validate_policies(&rf.node, rf.policies, spec)?;

            match rf.kind {
                RawFactKind::State => {
                    let field = rf.field.filter(|f| !f.trim().is_empty()).ok_or_else(|| {
                        ManifestError::InvalidReference(format!(
                            "state fact {:?} missing non-empty field name",
                            rf.node
                        ))
                    })?;
                    if rf.concept.is_some() {
                        return Err(ManifestError::InvalidReference(format!(
                            "state fact {:?} must not declare concept",
                            rf.node
                        )));
                    }
                    if !global_state_fields.insert((raw_form.jurisdiction.clone(), field.clone())) {
                        return Err(ManifestError::Duplicate(format!(
                            "duplicate state field ({}, {})",
                            raw_form.jurisdiction, field
                        )));
                    }
                    let nonnegative = rf.nonnegative_public_amount.unwrap_or(false);
                    if nonnegative && rf.unit == FactUnit::Bool {
                        return Err(ManifestError::UnitMismatch(format!(
                            "bool state fact {:?} cannot declare nonnegative_public_amount",
                            rf.node
                        )));
                    }

                    let presence = if let Some(p_name) = rf.presence_node {
                        if p_name == rf.node {
                            return Err(ManifestError::PresenceError(format!(
                                "state fact {:?} cannot be its own presence_node",
                                rf.node
                            )));
                        }
                        if !global_presence_nodes.insert(p_name.clone()) {
                            return Err(ManifestError::Duplicate(format!(
                                "duplicate presence_node {p_name:?}"
                            )));
                        }
                        if !form_raw_fact_nodes.contains(&p_name) {
                            return Err(ManifestError::PresenceError(format!(
                                "presence_node {p_name:?} for {:?} must be a declared raw fact in form {:?}",
                                rf.node, raw_form.form
                            )));
                        }
                        let (p_id, p_spec) = resolve_fact_spec(graph, &raw_form.form, &p_name)?;
                        if p_spec.unit != FactUnit::Bool || p_spec.whole_dollars {
                            return Err(ManifestError::PresenceError(format!(
                                "presence_node {p_name:?} must be Bool with whole_dollars=false"
                            )));
                        }
                        let p_statuses: HashSet<FilingStatus> =
                            p_spec.policies.iter().map(|p| p.status).collect();
                        if p_statuses != active_statuses {
                            return Err(ManifestError::PresenceError(format!(
                                "presence_node {p_name:?} status set does not match owning fact {:?}",
                                rf.node
                            )));
                        }
                        Some(ValidatedPresence {
                            node_name: p_name,
                            node_id: p_id,
                        })
                    } else {
                        None
                    };

                    let mut seen_rw_ids = HashSet::new();
                    let mut required_when = Vec::with_capacity(rf.required_when.len());
                    for rw in rf.required_when {
                        if rw.id.trim().is_empty() || rw.description.trim().is_empty() {
                            return Err(ManifestError::ConditionError(format!(
                                "required_when on {:?} requires non-empty id and description",
                                rf.node
                            )));
                        }
                        if !seen_rw_ids.insert(rw.id.clone()) {
                            return Err(ManifestError::Duplicate(format!(
                                "duplicate required_when id {:?} on {:?}",
                                rw.id, rf.node
                            )));
                        }
                        match (rw.line, rw.statuses) {
                            (Some(line_name), Some(status_labels)) => {
                                if !rw.concepts.is_empty() || rw.unless_standard {
                                    return Err(ManifestError::ConditionError(format!(
                                        "line-based required_when {:?} must have empty concepts and unless_standard=false",
                                        rw.id
                                    )));
                                }
                                let statuses =
                                    parse_status_subset(&rw.id, &status_labels, &active_statuses)?;
                                let line_node =
                                    resolve_graph_node(graph, &raw_form.form, &line_name)?;
                                required_when.push(ValidatedRequiredWhen::ByLine {
                                    id: rw.id,
                                    statuses,
                                    line_name,
                                    line_node,
                                    description: rw.description,
                                });
                            }
                            (None, None) => {
                                if rw.concepts.is_empty() {
                                    return Err(ManifestError::ConditionError(format!(
                                        "concept-based required_when {:?} must list at least one concept",
                                        rw.id
                                    )));
                                }
                                let mut seen_concepts = HashSet::new();
                                for c in &rw.concepts {
                                    if !concepts.contains_key(c) {
                                        return Err(ManifestError::ConditionError(format!(
                                            "required_when {:?} references unknown concept {c:?}",
                                            rw.id
                                        )));
                                    }
                                    if !seen_concepts.insert(c.as_str()) {
                                        return Err(ManifestError::Duplicate(format!(
                                            "duplicate concept {c:?} in required_when {:?}",
                                            rw.id
                                        )));
                                    }
                                }
                                required_when.push(ValidatedRequiredWhen::ByConcepts {
                                    id: rw.id,
                                    concepts: rw.concepts,
                                    unless_standard: rw.unless_standard,
                                    description: rw.description,
                                });
                            }
                            _ => {
                                return Err(ManifestError::ConditionError(format!(
                                    "required_when {:?} must specify both line and statuses or neither",
                                    rw.id
                                )));
                            }
                        }
                    }

                    let mut seen_prw_ids = HashSet::new();
                    let mut planning_required_when =
                        Vec::with_capacity(rf.planning_required_when.len());
                    for prw in rf.planning_required_when {
                        if prw.id.trim().is_empty() || prw.description.trim().is_empty() {
                            return Err(ManifestError::ConditionError(format!(
                                "planning_required_when on {:?} requires non-empty id and description",
                                rf.node
                            )));
                        }
                        if !seen_prw_ids.insert(prw.id.clone()) {
                            return Err(ManifestError::Duplicate(format!(
                                "duplicate planning_required_when id {:?} on {:?}",
                                prw.id, rf.node
                            )));
                        }
                        let statuses =
                            parse_status_subset(&prw.id, &prw.statuses, &active_statuses)?;
                        let line_node = resolve_graph_node(graph, &raw_form.form, &prw.line)?;
                        let mut seen_exempt = HashSet::new();
                        let mut exempt_outputs = Vec::with_capacity(prw.exempt_outputs.len());
                        for ex in prw.exempt_outputs {
                            if !seen_exempt.insert(ex.clone()) {
                                return Err(ManifestError::Duplicate(format!(
                                    "duplicate exempt_output {ex:?} in planning_required_when {:?}",
                                    prw.id
                                )));
                            }
                            let ex_id = resolve_graph_node(graph, &raw_form.form, &ex)?;
                            exempt_outputs.push((ex, ex_id));
                        }
                        planning_required_when.push(ValidatedPlanningRequiredWhen {
                            id: prw.id,
                            statuses,
                            line_name: prw.line,
                            line_node,
                            exempt_outputs,
                            description: prw.description,
                        });
                    }

                    state_facts.push(ValidatedStateFact {
                        field,
                        node_name: rf.node,
                        node_id,
                        unit: rf.unit,
                        whole_dollars: rf.whole_dollars,
                        nonnegative_public_amount: nonnegative,
                        surfaces: rf.surfaces,
                        policies,
                        presence,
                        required_when,
                        planning_required_when,
                        description: rf.description,
                    });
                }
                RawFactKind::Bound => {
                    let concept = rf.concept.ok_or_else(|| {
                        ManifestError::InvalidReference(format!(
                            "bound fact {:?} missing concept",
                            rf.node
                        ))
                    })?;
                    if !concepts.contains_key(&concept) {
                        return Err(ManifestError::InvalidReference(format!(
                            "bound fact {:?} references unknown concept {concept:?}",
                            rf.node
                        )));
                    }
                    if !form_bound_concepts.insert(concept.clone()) {
                        return Err(ManifestError::Duplicate(format!(
                            "duplicate bound concept {concept:?} in form {:?}",
                            raw_form.form
                        )));
                    }
                    if rf.field.is_some()
                        || rf.presence_node.is_some()
                        || rf.nonnegative_public_amount.is_some()
                        || !rf.required_when.is_empty()
                        || !rf.planning_required_when.is_empty()
                    {
                        return Err(ManifestError::InvalidReference(format!(
                            "bound fact {:?} must not declare state-only attributes",
                            rf.node
                        )));
                    }
                    bound_facts.push(ValidatedBoundFact {
                        concept,
                        node_name: rf.node,
                        node_id,
                        unit: rf.unit,
                        whole_dollars: rf.whole_dollars,
                        policies,
                    });
                }
                RawFactKind::Raw => {
                    if rf.field.is_some()
                        || rf.concept.is_some()
                        || rf.presence_node.is_some()
                        || rf.nonnegative_public_amount.is_some()
                        || !rf.required_when.is_empty()
                        || !rf.planning_required_when.is_empty()
                    {
                        return Err(ManifestError::InvalidReference(format!(
                            "raw fact {:?} must not declare state/bound attributes",
                            rf.node
                        )));
                    }
                    raw_facts.push(ValidatedRawFact {
                        node_name: rf.node,
                        node_id,
                        unit: rf.unit,
                        whole_dollars: rf.whole_dollars,
                        policies,
                    });
                }
            }
        }

        let mut outputs = BTreeMap::new();
        for out in raw_form.outputs {
            if out.field.trim().is_empty() {
                return Err(ManifestError::InvalidReference(format!(
                    "empty output field in form {:?}",
                    raw_form.form
                )));
            }
            let out_id = resolve_graph_node(graph, &raw_form.form, &out.node)?;
            if outputs
                .insert(out.field.clone(), (out.node, out_id))
                .is_some()
            {
                return Err(ManifestError::Duplicate(format!(
                    "duplicate output field {:?} in form {:?}",
                    out.field, raw_form.form
                )));
            }
        }

        let admitted = admitted_form_set.contains(raw_form.jurisdiction.as_str());
        forms.insert(
            raw_form.jurisdiction.clone(),
            ValidatedForm {
                form: raw_form.form,
                jurisdiction: raw_form.jurisdiction,
                admitted,
                state_facts,
                bound_facts,
                raw_facts,
                outputs,
            },
        );
    }

    let mut no_tax = BTreeMap::new();
    for inv in raw.inventory {
        if inv.no_individual_income_tax.is_empty() {
            continue;
        }
        let prefix = inv.form.split('_').next().unwrap_or("");
        let jurisdiction = prefix.to_ascii_uppercase();
        if !is_valid_jurisdiction(&jurisdiction) {
            return Err(ManifestError::MetadataMismatch(format!(
                "invalid no-tax jurisdiction derived from inventory form {:?}",
                inv.form
            )));
        }
        if forms.contains_key(&jurisdiction) {
            return Err(ManifestError::Duplicate(format!(
                "jurisdiction {jurisdiction:?} appears in both forms and no_individual_income_tax"
            )));
        }
        let mut lines = Vec::with_capacity(inv.no_individual_income_tax.len());
        for decl in inv.no_individual_income_tax {
            if decl.statement.trim().is_empty() {
                return Err(ManifestError::MetadataMismatch(format!(
                    "empty no_individual_income_tax statement on {:?}",
                    inv.form
                )));
            }
            let node_id = resolve_graph_node(graph, &inv.form, &decl.node)?;
            lines.push((decl.node, node_id, decl.statement));
        }
        let admitted = admitted_no_tax_set.contains(jurisdiction.as_str());
        if no_tax
            .insert(
                jurisdiction.clone(),
                ValidatedNoTax {
                    jurisdiction,
                    form: inv.form,
                    admitted,
                    lines,
                },
            )
            .is_some()
        {
            return Err(ManifestError::Duplicate(
                "duplicate no_individual_income_tax jurisdiction".into(),
            ));
        }
    }

    Ok(ValidatedManifest {
        year: raw.year,
        schema_version: raw.schema_version,
        graph_sha256: raw.graph_sha256,
        concepts,
        forms,
        no_tax,
    })
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{json, Value};

    fn load_shipped_pair(year: u16) -> (&'static str, &'static str, Graph, Value) {
        let (_, graph_str, manifest_str) = shipped(year).expect("shipped year");
        let graph = Graph::from_json(graph_str).expect("valid shipped graph");
        let manifest: Value = serde_json::from_str(manifest_str).expect("valid manifest json");
        (graph_str, manifest_str, graph, manifest)
    }

    fn find_state_fact_mut<'a>(
        manifest: &'a mut Value,
        jurisdiction: &str,
        field: &str,
    ) -> &'a mut Value {
        manifest["forms"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|f| f["jurisdiction"] == jurisdiction)
            .unwrap()["facts"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|x| x["kind"] == "state" && x["field"] == field)
            .unwrap()
    }

    #[test]
    fn validates_both_authenticated_2024_and_2025_pairs() {
        for year in [2024u16, 2025u16] {
            let (_, graph_str, manifest_str) = shipped(year).expect("shipped pair");
            let validated =
                load_authenticated(year, graph_str, manifest_str).expect("manifest validates");

            assert_eq!(validated.year, year);
            assert_eq!(validated.schema_version, 3);
            assert_eq!(validated.graph_sha256.len(), 64);
            assert_eq!(validated.concepts.len(), 29);

            // Admitted scope: 15 declared forms + 8 no-tax states; MD preserved as excluded.
            let admitted_forms: Vec<_> = validated.admitted_forms().collect();
            let excluded_forms: Vec<_> = validated.excluded_forms().collect();
            let admitted_no_tax: Vec<_> = validated.admitted_no_tax().collect();
            assert_eq!(admitted_forms.len(), 15, "year {year}");
            assert_eq!(admitted_no_tax.len(), 8, "year {year}");
            assert!(admitted_no_tax.iter().all(|nt| {
                validated.is_admitted(&nt.jurisdiction)
                    && !nt.form.is_empty()
                    && !nt.lines.is_empty()
            }));
            assert_eq!(excluded_forms.len(), 1, "year {year}");
            assert_eq!(excluded_forms[0].jurisdiction, "MD");
            assert_eq!(excluded_forms[0].form, "md_502");
            assert!(!validated.is_admitted("MD"));
            assert_eq!(excluded_forms[0].state_facts.len(), 1);
            let md_itemized = &excluded_forms[0].state_facts[0];
            assert_eq!(md_itemized.field, "itemized_deductions");
            assert_eq!(md_itemized.node_name, "md_502_L17_itemized");
            assert_eq!(md_itemized.unit, FactUnit::Dollars);
            assert!(!md_itemized.surfaces.is_empty());
            assert!(!md_itemized.description.is_empty());
            let _ = (
                md_itemized.node_id,
                md_itemized.whole_dollars,
                md_itemized.nonnegative_public_amount,
            );

            // Exact admitted-15 inventory metrics pinned in tenforty-6j67.2.
            let total_state_fields: usize =
                admitted_forms.iter().map(|f| f.state_facts.len()).sum();
            let total_active_policies: usize = admitted_forms
                .iter()
                .flat_map(|f| &f.state_facts)
                .map(|sf| sf.policies.len())
                .sum();
            let subset_fields: usize = admitted_forms
                .iter()
                .flat_map(|f| &f.state_facts)
                .filter(|sf| sf.policies.len() < 5)
                .count();
            let presence_flags: usize = admitted_forms
                .iter()
                .flat_map(|f| &f.state_facts)
                .filter(|sf| sf.presence.is_some())
                .count();

            assert_eq!(total_state_fields, 85, "year {year}");
            assert_eq!(total_active_policies, 355, "year {year}");
            assert_eq!(subset_fields, 18, "year {year}");
            assert_eq!(presence_flags, 5, "year {year}");

            // Every admitted form resolves bound facts, raw facts, and public outputs.
            for form in &admitted_forms {
                assert!(!form.bound_facts.is_empty());
                assert!(!form.raw_facts.is_empty());
                assert!(!form.outputs.is_empty());
                for bf in &form.bound_facts {
                    assert!(!bf.concept.is_empty() && !bf.node_name.is_empty());
                    let _ = (bf.node_id, bf.unit, bf.whole_dollars, bf.policies.len());
                }
                for rf in &form.raw_facts {
                    assert!(!rf.node_name.is_empty());
                    let _ = (rf.node_id, rf.unit, rf.whole_dollars, rf.policies.len());
                }
            }

            // Provenance vs Absence: MS head_of_family_eligible retains silent_baseline
            // provenance (value=true on Head_of_House) separately from Absence::Baseline,
            // while Widow(er) is Required and the other 3 statuses are inactive.
            let ms = validated.forms.get("MS").expect("MS form");
            let hof = ms
                .state_facts
                .iter()
                .find(|sf| sf.field == "head_of_family_eligible")
                .expect("MS head_of_family_eligible");
            assert_eq!(hof.policies.len(), 2);
            let hoh = hof
                .policies
                .iter()
                .find(|p| p.status == FilingStatus::HeadOfHousehold)
                .expect("MS HoH policy");
            assert!(matches!(hoh.absence, Absence::Baseline { value: true }));
            assert!(matches!(
                &hoh.provenance,
                PolicyProvenance::SilentBaseline {
                    value: true,
                    citation,
                    uncommon_because,
                } if !citation.is_empty() && !uncommon_because.is_empty()
            ));
            let qw = hof
                .policies
                .iter()
                .find(|p| p.status == FilingStatus::QualifyingWidow)
                .expect("MS QW policy");
            assert!(matches!(qw.absence, Absence::Required));
            assert_eq!(qw.provenance, PolicyProvenance::Required);

            // NJ retirement conditions + planning_required_when exempt outputs + presence resolve.
            let nj = validated.forms.get("NJ").expect("NJ form");
            let filer62 = nj
                .state_facts
                .iter()
                .find(|sf| sf.field == "filer_62_or_older")
                .expect("NJ filer_62_or_older");
            let pres = filer62.presence.as_ref().expect("NJ filer62 presence");
            assert_eq!(pres.node_name, "nj_1040_Filer62Given");
            let _ = pres.node_id;
            assert_eq!(filer62.required_when.len(), 1);
            match &filer62.required_when[0] {
                ValidatedRequiredWhen::ByLine {
                    id,
                    statuses,
                    line_name,
                    line_node,
                    description,
                } => {
                    assert!(!id.is_empty() && !statuses.is_empty() && !description.is_empty());
                    assert_eq!(line_name, "nj_1040_Filer62Needed");
                    let _ = *line_node;
                }
                ValidatedRequiredWhen::ByConcepts { .. } => panic!("expected ByLine"),
            }
            assert_eq!(filer62.planning_required_when.len(), 1);
            let prw = &filer62.planning_required_when[0];
            assert!(!prw.id.is_empty() && !prw.statuses.is_empty() && !prw.description.is_empty());
            assert_eq!(prw.line_name, "nj_1040_Filer62NeededForIncome");
            let _ = prw.line_node;
            assert!(!prw.exempt_outputs.is_empty());

            // CA concept-based required_when resolves cleanly.
            let ca = validated.forms.get("CA").expect("CA form");
            let sch1 = ca
                .state_facts
                .iter()
                .find(|sf| sf.field == "taxable_other_income")
                .expect("CA taxable_other_income");
            assert!(matches!(
                &sch1.required_when[0],
                ValidatedRequiredWhen::ByConcepts {
                    id,
                    concepts,
                    unless_standard,
                    description,
                } if !id.is_empty() && !concepts.is_empty() && !*unless_standard && !description.is_empty()
            ));
        }
    }

    #[test]
    fn rejects_unauthenticated_graph_manifest_or_year() {
        let (_, graph_str, manifest_str) = shipped(2025).unwrap();

        assert!(matches!(
            load_authenticated(2028, graph_str, manifest_str),
            Err(ManifestError::UnsupportedYear(2028))
        ));

        let tampered_graph = format!("{graph_str} ");
        assert!(matches!(
            load_authenticated(2025, &tampered_graph, manifest_str),
            Err(ManifestError::GraphAuthenticationFailed(2025))
        ));

        let tampered_manifest = format!("{manifest_str} ");
        assert!(matches!(
            load_authenticated(2025, graph_str, &tampered_manifest),
            Err(ManifestError::ManifestAuthenticationFailed(2025))
        ));
    }

    #[test]
    fn rejects_malformed_pairs_duplicates_bindings_and_conditions() {
        let (_, _, graph, base) = load_shipped_pair(2025);

        type Mutation = (&'static str, fn(&mut Value));
        let cases: &[Mutation] = &[
            ("wrong_manifest_version", |v| {
                v["manifest_version"] = json!(99);
            }),
            ("wrong_year", |v| {
                v["year"] = json!(2028);
            }),
            ("wrong_schema_version", |v| {
                v["schema_version"] = json!(99);
            }),
            ("bad_graph_sha256", |v| {
                v["graph_sha256"] = json!("not-a-hex-digest");
            }),
            ("unknown_unit", |v| {
                find_state_fact_mut(v, "IN", "county_code")["unit"] = json!("Days");
            }),
            ("unit_mismatch", |v| {
                find_state_fact_mut(v, "IN", "county_code")["unit"] = json!("Dollars");
            }),
            ("whole_dollars_mismatch", |v| {
                let f = find_state_fact_mut(v, "NJ", "state_wages");
                let cur = f["whole_dollars"].as_bool().unwrap();
                f["whole_dollars"] = json!(!cur);
            }),
            ("unknown_status", |v| {
                find_state_fact_mut(v, "IN", "county_code")["policies"][0]["status"] =
                    json!("UnknownStatus");
            }),
            ("missing_status_policy", |v| {
                find_state_fact_mut(v, "IN", "county_code")["policies"]
                    .as_array_mut()
                    .unwrap()
                    .pop();
            }),
            ("duplicate_status_policy", |v| {
                let policies = find_state_fact_mut(v, "IN", "county_code")["policies"]
                    .as_array_mut()
                    .unwrap();
                policies[1] = policies[0].clone();
            }),
            ("wrong_absence_policy", |v| {
                find_state_fact_mut(v, "IN", "county_code")["policies"][0] =
                    json!({"status": "Single", "absence": "zero"});
            }),
            ("unknown_absence_variant", |v| {
                find_state_fact_mut(v, "IN", "county_code")["policies"][0] =
                    json!({"status": "Single", "absence": "magic_default"});
            }),
            ("missing_baseline_citation", |v| {
                find_state_fact_mut(v, "MS", "head_of_family_eligible")["policies"][0]
                    ["citation"] = json!("   ");
            }),
            ("missing_silent_baseline_reason", |v| {
                find_state_fact_mut(v, "MS", "head_of_family_eligible")["policies"][0]
                    ["uncommon_because"] = json!("");
            }),
            ("foreign_fact_node", |v| {
                find_state_fact_mut(v, "IN", "county_code")["node"] = json!("nj_1040_Filer62");
            }),
            ("missing_graph_node", |v| {
                find_state_fact_mut(v, "IN", "county_code")["node"] = json!("in_it40_DoesNotExist");
            }),
            ("duplicate_state_field", |v| {
                let facts = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "IN")
                    .unwrap()["facts"]
                    .as_array_mut()
                    .unwrap();
                let dup = facts
                    .iter()
                    .find(|x| x["kind"] == "state" && x["field"] == "county_code")
                    .unwrap()
                    .clone();
                facts.push(dup);
            }),
            ("same_type_wrong_binding_state_to_bound_dollars", |v| {
                // Point NJ state_wages (Dollars) at NJ's bound wages node (also Dollars).
                let nj = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NJ")
                    .unwrap();
                let bound_dollars = nj["facts"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .find(|x| x["kind"] == "bound" && x["unit"] == "Dollars")
                    .unwrap()["node"]
                    .as_str()
                    .unwrap()
                    .to_owned();
                let sw = nj["facts"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|x| x["kind"] == "state" && x["field"] == "state_wages")
                    .unwrap();
                sw["node"] = json!(bound_dollars);
            }),
            ("same_type_duplicate_state_to_state_dollars", |v| {
                // Point CA taxable_other_income (Dollars) at CA alternative_minimum_tax (Dollars).
                let ca = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "CA")
                    .unwrap();
                let other_node = ca["facts"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .find(|x| x["kind"] == "state" && x["field"] == "alternative_minimum_tax")
                    .unwrap()["node"]
                    .as_str()
                    .unwrap()
                    .to_owned();
                let target = ca["facts"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|x| x["kind"] == "state" && x["field"] == "taxable_other_income")
                    .unwrap();
                target["node"] = json!(other_node);
            }),
            ("duplicate_bound_concept", |v| {
                let nj_facts = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NJ")
                    .unwrap()["facts"]
                    .as_array_mut()
                    .unwrap();
                let first_concept = nj_facts.iter().find(|x| x["kind"] == "bound").unwrap()
                    ["concept"]
                    .as_str()
                    .unwrap()
                    .to_owned();
                let second_bound = nj_facts
                    .iter_mut()
                    .filter(|x| x["kind"] == "bound")
                    .nth(1)
                    .unwrap();
                second_bound["concept"] = json!(first_concept);
            }),
            ("unknown_bound_concept", |v| {
                let bound = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NJ")
                    .unwrap()["facts"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|x| x["kind"] == "bound")
                    .unwrap();
                bound["concept"] = json!("nonexistent-concept");
            }),
            ("presence_node_wrong_status_and_duplicate", |v| {
                find_state_fact_mut(v, "NJ", "spouse_62_or_older")["presence_node"] =
                    json!("nj_1040_Filer62Given");
            }),
            ("presence_node_hijacks_same_type_state_bool", |v| {
                find_state_fact_mut(v, "NJ", "filer_62_or_older")["presence_node"] =
                    json!("nj_1040_Spouse62");
            }),
            ("presence_node_foreign", |v| {
                find_state_fact_mut(v, "PA", "state_wages")["presence_node"] =
                    json!("nj_1040_Filer62Given");
            }),
            ("required_when_unknown_concept", |v| {
                find_state_fact_mut(v, "CA", "taxable_other_income")["required_when"][0]
                    ["concepts"]
                    .as_array_mut()
                    .unwrap()
                    .push(json!("made-up-concept"));
            }),
            ("required_when_foreign_line", |v| {
                find_state_fact_mut(v, "NJ", "filer_62_or_older")["required_when"][0]["line"] =
                    json!("pa_40_L1aStateWages_state_wages");
            }),
            ("required_when_inactive_status", |v| {
                // spouse_62_or_older is active only on Married/Joint; adding Single must fail.
                find_state_fact_mut(v, "NJ", "spouse_62_or_older")["required_when"][0]["statuses"]
                    .as_array_mut()
                    .unwrap()
                    .push(json!("Single"));
            }),
            ("planning_required_when_foreign_exempt_output", |v| {
                find_state_fact_mut(v, "NJ", "filer_62_or_older")["planning_required_when"][0]
                    ["exempt_outputs"]
                    .as_array_mut()
                    .unwrap()
                    .push(json!("pa_40_L1aStateWages_state_wages"));
            }),
            ("planning_required_when_duplicate_exempt_output", |v| {
                let ex = find_state_fact_mut(v, "NJ", "filer_62_or_older")
                    ["planning_required_when"][0]["exempt_outputs"]
                    .as_array_mut()
                    .unwrap();
                let first = ex[0].clone();
                ex.push(first);
            }),
            ("nonnegative_on_bool_fact", |v| {
                find_state_fact_mut(v, "NJ", "filer_62_or_older")["nonnegative_public_amount"] =
                    json!(true);
            }),
            ("no_tax_overlap_with_declared_form", |v| {
                v["inventory"].as_array_mut().unwrap().push(json!({
                    "form": "nj_notax",
                    "no_individual_income_tax": [
                        {"statement": "bogus", "node": "nj_notax_L1"}
                    ]
                }));
            }),
        ];

        for &(label, mutate) in cases {
            let mut mutated = base.clone();
            mutate(&mut mutated);
            let serialized = serde_json::to_string(&mutated).unwrap();
            let err = validate_manifest_against_graph(&graph, &serialized)
                .expect_err(&format!("expected rejection for mutation {label}"));
            assert!(
                !err.to_string().is_empty(),
                "empty error message for mutation {label}"
            );
        }
    }
}
