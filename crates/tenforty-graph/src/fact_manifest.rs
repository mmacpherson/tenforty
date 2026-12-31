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
use crate::fact::{Absence, ComparisonOp, FactSpec, FactUnit};
use crate::graph::{FilingStatus, Graph, NodeId, Op};
use crate::shipped::shipped;
use serde::Deserialize;
use std::collections::{BTreeMap, HashMap, HashSet};
use thiserror::Error;

mod lowering;
mod reporting;

pub(crate) use lowering::{
    Condition, DerivationKind, DerivationTable, FederalFact, FederalSource, Quantity,
    COMPONENT_PARTS, DEDUCTION_ELECTIONS,
};
pub(crate) use reporting::{
    InputOp, ReportCondition, ReportValue, ValidatedInputInvariant, ValidatedReportedWhen,
};

const EXPECTED_MANIFEST_VERSION: u32 = 4;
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
    #[error("incomplete form declaration: {0}")]
    IncompleteDeclaration(String),
    #[cfg(test)]
    #[error("public semantic binding mismatch: {0}")]
    BindingMismatch(String),
}

// ---------------------------------------------------------------------------
// SHA-256 helper backed by the standard `sha2` dev-dependency (tests only)
// ---------------------------------------------------------------------------

#[cfg(test)]
fn sha256_hex(data: &[u8]) -> String {
    use sha2::{Digest as _, Sha256};
    use std::fmt::Write as _;

    let digest = Sha256::digest(data);
    let mut out = String::with_capacity(64);
    for byte in digest {
        let _ = write!(&mut out, "{byte:02x}");
    }
    out
}

// ---------------------------------------------------------------------------
// Raw deserialized schema (strict on fact/policy/condition/output/inventory)
// ---------------------------------------------------------------------------

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawManifest {
    manifest_version: u32,
    schema_version: u32,
    graph_sha256: String,
    year: u16,
    predicate_value_domain: String,
    concepts: Vec<RawConcept>,
    derivations: Vec<lowering::RawDerivation>,
    context_fields: Vec<String>,
    #[allow(dead_code)]
    derived_fields: Vec<String>,
    federal: lowering::RawFederal,
    forms: Vec<RawForm>,
    inventory: Vec<RawInventory>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
pub(crate) enum ConceptUnit {
    Boolean,
    Money,
    NumberOfPeople,
}

impl ConceptUnit {
    fn compatible_with(self, fact_unit: FactUnit) -> bool {
        matches!(
            (self, fact_unit),
            (Self::Boolean, FactUnit::Bool)
                | (Self::Money, FactUnit::Dollars)
                | (Self::NumberOfPeople, FactUnit::Count)
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
pub(crate) enum ConceptOwnership {
    Household,
    Person,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
pub(crate) enum ConceptMeaning {
    Amount,
    Derived,
    Gross,
    Indicator,
    Net,
    Population,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawConcept {
    id: String,
    field: String,
    unit: ConceptUnit,
    ownership: ConceptOwnership,
    meaning: ConceptMeaning,
    #[allow(dead_code)]
    aliases: Vec<String>,
    #[serde(default)]
    nonnegative_public_amount: Option<bool>,
}

#[derive(Deserialize)]
struct RawForm {
    form: String,
    jurisdiction: String,
    facts: Vec<RawFact>,
    outputs: Vec<RawOutput>,
    #[serde(default)]
    conventions: Vec<RawConvention>,
    #[serde(default)]
    line_conventions: Vec<RawLineConvention>,
    reported_when: Vec<reporting::RawReportedWhen>,
    #[serde(default)]
    invariants: Vec<RawInvariant>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawConvention {
    id: String,
    input: String,
    equals: String,
    #[serde(default)]
    unless_supplied: Vec<String>,
    message: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawLineConvention {
    id: String,
    input: String,
    node: String,
    eitc_undetermined_only: bool,
    message: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawInvariant {
    id: String,
    statuses: Vec<String>,
    #[serde(default)]
    when_present: Vec<String>,
    #[serde(default)]
    when_true: Vec<String>,
    predicates: Vec<RawInvariantComparison>,
    message: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawInvariantComparison {
    op: ComparisonOp,
    left: RawInvariantQuantity,
    right: RawInvariantQuantity,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum RawInvariantQuantity {
    Integer {
        integer: i64,
    },
    Node {
        node: String,
    },
    Sum {
        sum: Vec<RawInvariantQuantity>,
    },
    Subtract {
        subtract: [Box<RawInvariantQuantity>; 2],
    },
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
    bound: usize,
    #[serde(default)]
    state: usize,
    #[serde(default)]
    raw: usize,
    #[serde(default)]
    derived: usize,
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
#[cfg_attr(not(test), allow(dead_code))]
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
#[cfg_attr(not(test), allow(dead_code))]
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
#[cfg_attr(not(test), allow(dead_code))]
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
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) struct ValidatedRawFact {
    pub(crate) node_name: String,
    pub(crate) node_id: NodeId,
    pub(crate) unit: FactUnit,
    pub(crate) whole_dollars: bool,
    pub(crate) policies: Vec<ValidatedPolicy>,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedConvention {
    pub(crate) id: String,
    pub(crate) input: String,
    pub(crate) equals: String,
    pub(crate) unless_supplied: Vec<String>,
    #[allow(dead_code)]
    pub(crate) message: String,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedLineConvention {
    pub(crate) id: String,
    #[allow(dead_code)]
    pub(crate) input: String,
    pub(crate) node_name: String,
    #[allow(dead_code)]
    pub(crate) node_id: NodeId,
    pub(crate) eitc_undetermined_only: bool,
    #[allow(dead_code)]
    pub(crate) message: String,
}

#[derive(Debug, Clone)]
pub(crate) enum ValidatedInvariantQuantity {
    Integer(i64),
    Node(NodeId),
    Sum(Vec<ValidatedInvariantQuantity>),
    Subtract(
        Box<ValidatedInvariantQuantity>,
        Box<ValidatedInvariantQuantity>,
    ),
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedInvariantComparison {
    pub(crate) op: ComparisonOp,
    pub(crate) left: ValidatedInvariantQuantity,
    pub(crate) right: ValidatedInvariantQuantity,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedInvariant {
    pub(crate) id: String,
    pub(crate) statuses: Vec<FilingStatus>,
    pub(crate) when_present: Vec<(String, NodeId)>,
    pub(crate) when_true: Vec<(String, NodeId)>,
    pub(crate) predicates: Vec<ValidatedInvariantComparison>,
    pub(crate) message: String,
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedForm {
    pub(crate) form: String,
    pub(crate) jurisdiction: String,
    pub(crate) admitted: bool,
    pub(crate) state_facts: Vec<ValidatedStateFact>,
    pub(crate) bound_facts: Vec<ValidatedBoundFact>,
    #[allow(dead_code)]
    pub(crate) raw_facts: Vec<ValidatedRawFact>,
    #[allow(dead_code)]
    pub(crate) outputs: BTreeMap<String, (String, NodeId)>,
    pub(crate) conventions: Vec<ValidatedConvention>,
    pub(crate) line_conventions: Vec<ValidatedLineConvention>,
    pub(crate) reported_when: Vec<ValidatedReportedWhen>,
    pub(crate) invariants: Vec<ValidatedInvariant>,
}

#[derive(Debug, Clone)]
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) struct ValidatedNoTax {
    pub(crate) jurisdiction: String,
    pub(crate) form: String,
    pub(crate) admitted: bool,
    pub(crate) lines: Vec<(String, NodeId, String)>,
}

#[derive(Debug, Clone)]
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) struct ValidatedConcept {
    pub(crate) field: String,
    pub(crate) unit: ConceptUnit,
    pub(crate) ownership: ConceptOwnership,
    pub(crate) meaning: ConceptMeaning,
    /// The public input refuses a negative amount.
    pub(crate) nonnegative_public_amount: bool,
}

#[derive(Debug, Clone)]
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) struct ValidatedManifest {
    pub(crate) year: u16,
    pub(crate) schema_version: u32,
    pub(crate) graph_sha256: String,
    pub(crate) concepts: BTreeMap<String, ValidatedConcept>,
    pub(crate) forms: BTreeMap<String, ValidatedForm>,
    pub(crate) no_tax: BTreeMap<String, ValidatedNoTax>,
    pub(crate) derivations: DerivationTable,
    pub(crate) federal_facts: Vec<FederalFact>,
    pub(crate) federal_reported_when: Vec<ValidatedReportedWhen>,
    pub(crate) federal_invariants: Vec<ValidatedInputInvariant>,
}

/// Canonical public semantic bindings that cannot be inferred from graph `Op::Fact`
/// structure alone (e.g. two same-unit, same-policy fields on the same form).
#[cfg(test)]
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct PublicBindingProjection {
    pub(crate) state_facts: BTreeMap<(String, String), String>,
    pub(crate) presence_nodes: BTreeMap<(String, String), Option<String>>,
    pub(crate) bound_facts: BTreeMap<(String, String), String>,
    pub(crate) outputs: BTreeMap<(String, String), String>,
}

impl ValidatedManifest {
    #[cfg(test)]
    pub(crate) fn public_bindings(&self) -> PublicBindingProjection {
        let mut state_facts = BTreeMap::new();
        let mut presence_nodes = BTreeMap::new();
        let mut bound_facts = BTreeMap::new();
        let mut outputs = BTreeMap::new();
        for form in self.forms.values() {
            for sf in &form.state_facts {
                let key = (form.jurisdiction.clone(), sf.field.clone());
                state_facts.insert(key.clone(), sf.node_name.clone());
                presence_nodes.insert(key, sf.presence.as_ref().map(|p| p.node_name.clone()));
            }
            for bf in &form.bound_facts {
                bound_facts.insert(
                    (form.form.clone(), bf.concept.clone()),
                    bf.node_name.clone(),
                );
            }
            for (field, (node_name, _)) in &form.outputs {
                outputs.insert(
                    (form.jurisdiction.clone(), field.clone()),
                    node_name.clone(),
                );
            }
        }
        PublicBindingProjection {
            state_facts,
            presence_nodes,
            bound_facts,
            outputs,
        }
    }

    pub(crate) fn is_admitted(&self, jurisdiction: &str) -> bool {
        self.forms.get(jurisdiction).is_some_and(|f| f.admitted)
            || self.no_tax.get(jurisdiction).is_some_and(|n| n.admitted)
    }

    #[cfg(test)]
    pub(crate) fn admitted_forms(&self) -> impl Iterator<Item = &ValidatedForm> {
        self.forms.values().filter(|f| f.admitted)
    }

    #[cfg(test)]
    pub(crate) fn excluded_forms(&self) -> impl Iterator<Item = &ValidatedForm> {
        self.forms.values().filter(|f| !f.admitted)
    }

    #[cfg(test)]
    pub(crate) fn admitted_no_tax(&self) -> impl Iterator<Item = &ValidatedNoTax> {
        self.no_tax.values().filter(|n| n.admitted)
    }
}

// ---------------------------------------------------------------------------
// Validation helpers
// ---------------------------------------------------------------------------

pub(crate) fn parse_status(label: &str) -> Result<FilingStatus, ManifestError> {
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

/// Verify that `candidate`'s public semantic bindings match the canonical
/// authenticated projection `canonical`. Separated from structural validation
/// so structural mutation tests remain non-vacuous while silent same-type
/// field/node swaps are still rejected before public use.
#[cfg(test)]
pub(crate) fn verify_public_bindings(
    candidate: &ValidatedManifest,
    canonical: &ValidatedManifest,
) -> Result<(), ManifestError> {
    let cand = candidate.public_bindings();
    let canon = canonical.public_bindings();
    if cand.state_facts != canon.state_facts {
        return Err(ManifestError::BindingMismatch(
            "state fact (jurisdiction, field) -> node mapping differs from canonical projection"
                .into(),
        ));
    }
    if cand.presence_nodes != canon.presence_nodes {
        return Err(ManifestError::BindingMismatch(
            "presence_node mapping differs from canonical projection".into(),
        ));
    }
    if cand.bound_facts != canon.bound_facts {
        return Err(ManifestError::BindingMismatch(
            "bound fact (form, concept) -> node mapping differs from canonical projection".into(),
        ));
    }
    if cand.outputs != canon.outputs {
        return Err(ManifestError::BindingMismatch(
            "public output (jurisdiction, field) -> node mapping differs from canonical projection"
                .into(),
        ));
    }
    Ok(())
}

fn validate_invariant_quantity<S, T>(
    graph: &Graph<S, T>,
    form_name: &str,
    qty: RawInvariantQuantity,
) -> Result<ValidatedInvariantQuantity, ManifestError> {
    match qty {
        RawInvariantQuantity::Integer { integer } => {
            Ok(ValidatedInvariantQuantity::Integer(integer))
        }
        RawInvariantQuantity::Node { node } => {
            let node_id = resolve_graph_node(graph, form_name, &node)?;
            Ok(ValidatedInvariantQuantity::Node(node_id))
        }
        RawInvariantQuantity::Sum { sum } => {
            let terms = sum
                .into_iter()
                .map(|q| validate_invariant_quantity(graph, form_name, q))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(ValidatedInvariantQuantity::Sum(terms))
        }
        RawInvariantQuantity::Subtract { subtract: [l, r] } => {
            Ok(ValidatedInvariantQuantity::Subtract(
                Box::new(validate_invariant_quantity(graph, form_name, *l)?),
                Box::new(validate_invariant_quantity(graph, form_name, *r)?),
            ))
        }
    }
}

/// Authenticate `(year, graph_json, manifest_json)` against bundled shipped
/// artifacts, load the exact graph under `ExactLimits::default()`, and validate
/// the typed manifest against the loaded graph.
pub(crate) fn load_authenticated_pair(
    year: u16,
    graph_json: &str,
    manifest_json: &str,
) -> Result<(ExactGraph, ValidatedManifest), ManifestError> {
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
    #[cfg(test)]
    let validated = {
        let actual_sha256 = sha256_hex(graph_json.as_bytes());
        validate_manifest_against_graph_inner(&exact.data, Some(&actual_sha256), manifest_json)?
    };
    #[cfg(not(test))]
    let validated = validate_manifest_against_graph_inner(&exact.data, None, manifest_json)?;
    Ok((exact, validated))
}

#[cfg(test)]
pub(crate) fn load_authenticated(
    year: u16,
    graph_json: &str,
    manifest_json: &str,
) -> Result<ValidatedManifest, ManifestError> {
    load_authenticated_pair(year, graph_json, manifest_json).map(|(_, manifest)| manifest)
}

/// Parse and structurally validate `manifest_json` against `graph` and its
/// actual SHA-256 digest `actual_graph_sha256`.
#[cfg(test)]
pub(crate) fn validate_manifest_against_graph<S, T>(
    graph: &Graph<S, T>,
    actual_graph_sha256: &str,
    manifest_json: &str,
) -> Result<ValidatedManifest, ManifestError> {
    validate_manifest_against_graph_inner(graph, Some(actual_graph_sha256), manifest_json)
}

fn validate_manifest_against_graph_inner<S, T>(
    graph: &Graph<S, T>,
    actual_graph_sha256: Option<&str>,
    manifest_json: &str,
) -> Result<ValidatedManifest, ManifestError> {
    if manifest_json.len() > MAX_MANIFEST_BYTES {
        return Err(ManifestError::ManifestTooLarge {
            len: manifest_json.len(),
        });
    }
    let mut raw: RawManifest = serde_json::from_str(manifest_json)?;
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
    if !is_valid_sha256_hex(&raw.graph_sha256)
        || actual_graph_sha256.is_some_and(|expected| raw.graph_sha256 != expected)
    {
        return Err(ManifestError::MetadataMismatch(format!(
            "graph_sha256 {:?} does not match actual graph SHA-256 {:?}",
            raw.graph_sha256, actual_graph_sha256
        )));
    }

    let graph_output_ids: HashSet<NodeId> = graph.outputs.iter().copied().collect();

    let mut concepts = BTreeMap::new();
    let mut seen_concept_fields = HashSet::new();
    for concept in raw.concepts {
        if concept.id.trim().is_empty() || concept.field.trim().is_empty() {
            return Err(ManifestError::InvalidReference(
                "concept id and field must be non-empty".into(),
            ));
        }
        let nonnegative = match concept.nonnegative_public_amount {
            None => false,
            Some(true) if concept.unit == ConceptUnit::Money => true,
            Some(_) => {
                return Err(ManifestError::UnitMismatch(format!(
                    "concept {:?} may declare nonnegative_public_amount only as true on a Money concept",
                    concept.id
                )));
            }
        };
        if concepts
            .insert(
                concept.id.clone(),
                ValidatedConcept {
                    field: concept.field.clone(),
                    unit: concept.unit,
                    ownership: concept.ownership,
                    meaning: concept.meaning,
                    nonnegative_public_amount: nonnegative,
                },
            )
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

    let derivations =
        lowering::validate_derivations(raw.derivations, &concepts, &raw.context_fields)?;
    let federal_reported_when = reporting::validate_federal_reported_when(
        std::mem::take(&mut raw.federal.reported_when),
        &concepts,
    )?;
    let federal_invariants = reporting::validate_federal_invariants(
        std::mem::take(&mut raw.federal.invariants),
        &concepts,
    )?;
    let (federal_facts, federal_counts) =
        lowering::validate_federal(raw.federal, graph, &concepts, &derivations)?;

    let admitted_form_set: HashSet<&str> = ADMITTED_FORM_JURISDICTIONS.iter().copied().collect();
    let admitted_no_tax_set: HashSet<&str> =
        ADMITTED_NO_TAX_JURISDICTIONS.iter().copied().collect();

    let mut forms = BTreeMap::new();
    let mut seen_form_ids = HashSet::new();
    let mut global_fact_nodes: HashMap<String, RawFactKind> = HashMap::new();
    let mut global_state_fields: HashSet<(String, String)> = HashSet::new();
    let mut global_presence_nodes: HashSet<String> = HashSet::new();

    for raw_form in raw.forms {
        if !is_valid_jurisdiction(&raw_form.jurisdiction) || raw_form.jurisdiction == "US" {
            return Err(ManifestError::MetadataMismatch(format!(
                "invalid jurisdiction {:?}",
                raw_form.jurisdiction
            )));
        }
        let expected_juris = raw_form
            .form
            .split('_')
            .next()
            .map(str::to_ascii_uppercase)
            .unwrap_or_default();
        if expected_juris != raw_form.jurisdiction {
            return Err(ManifestError::MetadataMismatch(format!(
                "form {:?} prefix implies jurisdiction {:?}, not {:?}",
                raw_form.form, expected_juris, raw_form.jurisdiction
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
        let mut form_declared_nodes: HashSet<String> = HashSet::new();
        let mut form_raw_fact_nodes: HashSet<String> = HashSet::new();
        for rf in &raw_form.facts {
            if let Some(prev_kind) = global_fact_nodes.insert(rf.node.clone(), rf.kind) {
                return Err(ManifestError::Duplicate(format!(
                    "duplicate fact target node {:?} (previous {:?}, new {:?})",
                    rf.node, prev_kind, rf.kind
                )));
            }
            form_declared_nodes.insert(rf.node.clone());
            if rf.kind == RawFactKind::Raw {
                form_raw_fact_nodes.insert(rf.node.clone());
            }
        }

        // Completeness: every `Op::Fact` node in the graph owned by this form must be declared.
        let form_prefix = format!("{}_", raw_form.form);
        for node in graph.nodes.values() {
            if matches!(node.op, Op::Fact { .. }) {
                if let Some(name) = node.name.as_deref() {
                    if name.starts_with(&form_prefix) && !form_declared_nodes.contains(name) {
                        return Err(ManifestError::IncompleteDeclaration(format!(
                            "graph Op::Fact {name:?} owned by form {:?} is omitted from manifest",
                            raw_form.form
                        )));
                    }
                }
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
                            if !graph_output_ids.contains(&ex_id) {
                                return Err(ManifestError::InvalidReference(format!(
                                    "exempt_output {ex:?} in {:?} is not a declared graph output",
                                    prw.id
                                )));
                            }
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
                    let concept_meta = concepts.get(&concept).ok_or_else(|| {
                        ManifestError::InvalidReference(format!(
                            "bound fact {:?} references unknown concept {concept:?}",
                            rf.node
                        ))
                    })?;
                    if !concept_meta.unit.compatible_with(rf.unit) {
                        return Err(ManifestError::UnitMismatch(format!(
                            "bound fact {:?} unit {:?} is incompatible with concept {concept:?} unit {:?}",
                            rf.node, rf.unit, concept_meta.unit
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
            if !graph_output_ids.contains(&out_id) {
                return Err(ManifestError::InvalidReference(format!(
                    "output {:?} -> {:?} in form {:?} is not a declared graph output",
                    out.field, out.node, raw_form.form
                )));
            }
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

        let state_units: HashMap<&str, FactUnit> = state_facts
            .iter()
            .map(|sf| (sf.field.as_str(), sf.unit))
            .collect();
        let mut conventions = Vec::with_capacity(raw_form.conventions.len());
        for conv in raw_form.conventions {
            if conv.id.trim().is_empty() || conv.message.trim().is_empty() {
                return Err(ManifestError::MetadataMismatch(format!(
                    "convention in form {:?} requires non-empty id and message",
                    raw_form.form
                )));
            }
            for f in &conv.unless_supplied {
                if !state_units.contains_key(f.as_str()) {
                    return Err(ManifestError::InvalidReference(format!(
                        "convention {:?} references unknown state fact {f:?}",
                        conv.id
                    )));
                }
            }
            conventions.push(ValidatedConvention {
                id: conv.id,
                input: conv.input,
                equals: conv.equals,
                unless_supplied: conv.unless_supplied,
                message: conv.message,
            });
        }

        let mut line_conventions = Vec::with_capacity(raw_form.line_conventions.len());
        for lc in raw_form.line_conventions {
            if lc.id.trim().is_empty() || lc.message.trim().is_empty() {
                return Err(ManifestError::MetadataMismatch(format!(
                    "line_convention in form {:?} requires non-empty id and message",
                    raw_form.form
                )));
            }
            let lc_node_id = resolve_graph_node(graph, &raw_form.form, &lc.node)?;
            line_conventions.push(ValidatedLineConvention {
                id: lc.id,
                input: lc.input,
                node_name: lc.node,
                node_id: lc_node_id,
                eitc_undetermined_only: lc.eitc_undetermined_only,
                message: lc.message,
            });
        }

        let reported_when = reporting::validate_reported_when(
            raw_form.reported_when,
            &raw_form.form,
            &raw_form.jurisdiction,
            &concepts,
            &state_units,
        )?;
        let mut reported_ids = HashSet::new();
        for id in conventions
            .iter()
            .map(|c| &c.id)
            .chain(line_conventions.iter().map(|c| &c.id))
            .chain(reported_when.iter().map(|r| &r.id))
        {
            if !reported_ids.insert(id.as_str()) {
                return Err(ManifestError::Duplicate(format!(
                    "reported assumption id {id:?} declared twice in form {:?}",
                    raw_form.form
                )));
            }
        }

        let mut invariants = Vec::with_capacity(raw_form.invariants.len());
        for inv in raw_form.invariants {
            if inv.id.trim().is_empty() || inv.message.trim().is_empty() {
                return Err(ManifestError::MetadataMismatch(format!(
                    "invariant in form {:?} requires non-empty id and message",
                    raw_form.form
                )));
            }
            let statuses = inv
                .statuses
                .iter()
                .map(|s| parse_status(s))
                .collect::<Result<Vec<_>, _>>()?;
            let when_present = inv
                .when_present
                .into_iter()
                .map(|n| Ok((n.clone(), resolve_graph_node(graph, &raw_form.form, &n)?)))
                .collect::<Result<Vec<_>, ManifestError>>()?;
            let when_true = inv
                .when_true
                .into_iter()
                .map(|n| Ok((n.clone(), resolve_graph_node(graph, &raw_form.form, &n)?)))
                .collect::<Result<Vec<_>, ManifestError>>()?;
            let predicates = inv
                .predicates
                .into_iter()
                .map(|p| {
                    Ok(ValidatedInvariantComparison {
                        op: p.op,
                        left: validate_invariant_quantity(graph, &raw_form.form, p.left)?,
                        right: validate_invariant_quantity(graph, &raw_form.form, p.right)?,
                    })
                })
                .collect::<Result<Vec<_>, ManifestError>>()?;
            invariants.push(ValidatedInvariant {
                id: inv.id,
                statuses,
                when_present,
                when_true,
                predicates,
                message: inv.message,
            });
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
                conventions,
                line_conventions,
                reported_when,
                invariants,
            },
        );
    }

    let mut no_tax = BTreeMap::new();
    let mut inv_by_form: HashMap<String, (usize, usize, usize)> = HashMap::new();
    let mut federal_inventory: HashMap<String, (usize, usize)> = HashMap::new();
    for inv in raw.inventory {
        if inv.form.starts_with("us_") {
            if inv.state != 0 || inv.raw != 0 {
                return Err(ManifestError::IncompleteDeclaration(format!(
                    "federal inventory row {:?} counts state or raw facts",
                    inv.form
                )));
            }
            federal_inventory.insert(inv.form.clone(), (inv.bound, inv.derived));
        } else if inv.derived != 0 {
            return Err(ManifestError::IncompleteDeclaration(format!(
                "inventory row {:?} counts derived facts outside a federal form",
                inv.form
            )));
        }
        inv_by_form.insert(inv.form.clone(), (inv.bound, inv.state, inv.raw));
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

    for form in forms.values() {
        let Some(&(inv_bound, inv_state, inv_raw)) = inv_by_form.get(&form.form) else {
            return Err(ManifestError::IncompleteDeclaration(format!(
                "declared form {:?} missing from inventory",
                form.form
            )));
        };
        if (inv_bound, inv_state, inv_raw)
            != (
                form.bound_facts.len(),
                form.state_facts.len(),
                form.raw_facts.len(),
            )
        {
            return Err(ManifestError::IncompleteDeclaration(format!(
                "inventory counts for {:?} ({inv_bound}, {inv_state}, {inv_raw}) != declared ({}, {}, {})",
                form.form,
                form.bound_facts.len(),
                form.state_facts.len(),
                form.raw_facts.len()
            )));
        }
    }

    if let Some(form) = federal_counts
        .keys()
        .find(|form| !federal_inventory.contains_key(*form))
    {
        return Err(ManifestError::IncompleteDeclaration(format!(
            "federal facts name form {form:?}, which has no inventory row"
        )));
    }
    for (form, inventory_counts) in &federal_inventory {
        let declared = federal_counts.get(form).copied().unwrap_or_default();
        if *inventory_counts != declared {
            return Err(ManifestError::IncompleteDeclaration(format!(
                "federal inventory counts for {form:?} {inventory_counts:?} != declared {declared:?}"
            )));
        }
    }

    Ok(ValidatedManifest {
        year: raw.year,
        schema_version: raw.schema_version,
        graph_sha256: raw.graph_sha256,
        concepts,
        forms,
        no_tax,
        derivations,
        federal_facts,
        federal_reported_when,
        federal_invariants,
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

    fn form_mut<'a>(manifest: &'a mut Value, jurisdiction: &str) -> &'a mut Value {
        manifest["forms"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|f| f["jurisdiction"] == jurisdiction)
            .unwrap()
    }

    fn reported_mut<'a>(
        manifest: &'a mut Value,
        jurisdiction: &str,
        index: usize,
    ) -> &'a mut Value {
        &mut form_mut(manifest, jurisdiction)["reported_when"][index]
    }

    fn find_concept_mut<'a>(manifest: &'a mut Value, id: &str) -> &'a mut Value {
        manifest["concepts"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|c| c["id"] == id)
            .unwrap()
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

    fn validated_graph_input(year: u16, node: NodeId) -> bool {
        let (_, graph_str, _) = shipped(year).unwrap();
        Graph::from_json(graph_str).unwrap().inputs.contains(&node)
    }

    fn federal_fact_mut<'a>(manifest: &'a mut Value, node: &str) -> &'a mut Value {
        manifest["federal"]["facts"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|f| f["node"] == node)
            .unwrap()
    }

    fn derivation_mut<'a>(manifest: &'a mut Value, id: &str) -> &'a mut Value {
        manifest["derivations"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|d| d["id"] == id)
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
            assert_eq!(validated.graph_sha256, sha256_hex(graph_str.as_bytes()));
            assert_eq!(validated.concepts.len(), 55);
            assert_eq!(validated.derivations.ordered.len(), 12);
            assert_eq!(
                validated.federal_facts.len(),
                if year == 2025 { 53 } else { 50 }
            );
            assert!(validated.federal_facts.iter().all(|f| {
                f.form.starts_with("us_")
                    && f.node_name.starts_with(&f.form)
                    && !f.surfaces.is_empty()
                    && f.unit
                        == match &f.source {
                            FederalSource::Concept(c) => match validated.concepts[c].unit {
                                ConceptUnit::Boolean => FactUnit::Bool,
                                ConceptUnit::Money => FactUnit::Dollars,
                                ConceptUnit::NumberOfPeople => FactUnit::Count,
                            },
                            FederalSource::Derivation(d) => {
                                validated.derivations.get(d).unwrap().unit
                            }
                        }
                    && validated_graph_input(year, f.node_id)
            }));
            assert!(validated.concepts.values().all(|c| {
                !c.field.is_empty()
                    && matches!(
                        c.ownership,
                        ConceptOwnership::Household | ConceptOwnership::Person
                    )
                    && matches!(
                        c.meaning,
                        ConceptMeaning::Amount
                            | ConceptMeaning::Derived
                            | ConceptMeaning::Gross
                            | ConceptMeaning::Indicator
                            | ConceptMeaning::Net
                            | ConceptMeaning::Population
                    )
            }));
            verify_public_bindings(&validated, &validated).expect("canonical matches itself");

            // Admitted scope: 15 declared forms + 8 no-tax states.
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
            let mut excluded: Vec<_> = excluded_forms
                .iter()
                .map(|f| f.jurisdiction.as_str())
                .collect();
            excluded.sort_unstable();
            if year == 2025 {
                assert_eq!(excluded, ["GA", "IA", "MD"]);
            } else {
                assert_eq!(excluded, ["MD"]);
            }
            for jurisdiction in excluded {
                assert!(!validated.is_admitted(jurisdiction));
            }
            let md = excluded_forms
                .iter()
                .find(|f| f.jurisdiction == "MD")
                .unwrap();
            assert_eq!(md.form, "md_502");
            assert_eq!(md.state_facts.len(), 1);
            let md_itemized = &md.state_facts[0];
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

            assert_eq!(total_state_fields, 86, "year {year}");
            assert_eq!(total_active_policies, 360, "year {year}");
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
    fn derivation_tables_refuse_presence_of_derived_concepts_and_object_normalizations() {
        let (graph_str, manifest_str, graph, _) = load_shipped_pair(2025);
        let sha: String = {
            use sha2::{Digest as _, Sha256};
            Sha256::digest(graph_str.as_bytes())
                .iter()
                .map(|b| format!("{b:02x}"))
                .collect()
        };
        let validated = validate_manifest_against_graph(&graph, &sha, manifest_str).unwrap();
        let context = vec!["standard_or_itemized".to_owned()];
        let table = |derivations: Value| {
            let raw: Vec<lowering::RawDerivation> = serde_json::from_value(derivations).unwrap();
            lowering::validate_derivations(raw, &validated.concepts, &context)
        };
        assert!(table(json!([])).is_ok());
        let undefined_presence = table(json!([{
            "id": "eitc-qualifying-children", "kind": "concept", "unit": "Count",
            "value": {"if": {"when": {"present": "ctc-qualifying-children"},
                             "then": {"integer": 1}, "else": {"integer": 0}}}
        }]));
        assert!(
            matches!(undefined_presence, Err(ManifestError::ConditionError(_))),
            "{undefined_presence:?}"
        );
        let object_normalization = table(json!([{
            "id": "federal-itemized", "kind": "normalize", "unit": "Dollars",
            "value": {"integer": 0}
        }]));
        assert!(object_normalization.is_err(), "{object_normalization:?}");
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
    fn sha256_matches_nist_vectors_and_shipped_graphs() {
        assert_eq!(
            sha256_hex(b""),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            sha256_hex(b"abc"),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        for year in [2024u16, 2025u16] {
            let (_, graph_str, manifest_str) = shipped(year).unwrap();
            let manifest: Value = serde_json::from_str(manifest_str).unwrap();
            assert_eq!(
                sha256_hex(graph_str.as_bytes()),
                manifest["graph_sha256"].as_str().unwrap(),
                "shipped graph_sha256 mismatch for {year}"
            );
        }
    }

    #[test]
    fn rejects_same_type_semantic_swaps_via_canonical_binding_projection() {
        let (graph_str, manifest_str, graph, base) = load_shipped_pair(2025);
        let actual_sha = sha256_hex(graph_str.as_bytes());
        let canonical = load_authenticated(2025, graph_str, manifest_str).expect("canonical 2025");

        for swap_prop in ["node", "field"] {
            let mut mutated = base.clone();
            let nj_facts = mutated["forms"]
                .as_array_mut()
                .unwrap()
                .iter_mut()
                .find(|f| f["jurisdiction"] == "NJ")
                .unwrap()["facts"]
                .as_array_mut()
                .unwrap();
            let i = nj_facts
                .iter()
                .position(|x| x["field"] == "medical_expense_deduction")
                .unwrap();
            let j = nj_facts
                .iter()
                .position(|x| x["field"] == "property_tax_deduction")
                .unwrap();
            let tmp = nj_facts[i][swap_prop].clone();
            nj_facts[i][swap_prop] = nj_facts[j][swap_prop].clone();
            nj_facts[j][swap_prop] = tmp;

            // Structural validation still accepts the swap (proving it is not vacuous),
            // while canonical public-binding verification rejects it cleanly.
            let candidate =
                validate_manifest_against_graph(&graph, &actual_sha, &mutated.to_string())
                    .expect("same-type swap is structurally valid");
            assert!(
                matches!(
                    verify_public_bindings(&candidate, &canonical),
                    Err(ManifestError::BindingMismatch(_))
                ),
                "expected BindingMismatch for {swap_prop} swap"
            );
        }
    }

    #[test]
    fn shipped_reported_when_keeps_typed_values_and_conditions() {
        for year in [2024u16, 2025u16] {
            let (graph_str, _, graph, base) = load_shipped_pair(year);
            let actual_sha = sha256_hex(graph_str.as_bytes());
            let manifest =
                validate_manifest_against_graph(&graph, &actual_sha, &base.to_string()).unwrap();
            let declared: Vec<(&str, &str, Option<&str>, &ReportValue)> = manifest
                .forms
                .values()
                .flat_map(|form| {
                    form.reported_when.iter().map(move |r| {
                        (
                            form.jurisdiction.as_str(),
                            r.id.as_str(),
                            r.input.as_deref(),
                            &r.value,
                        )
                    })
                })
                .collect();
            let text = |t: &str| ReportValue::Text(t.to_owned());
            assert_eq!(
                declared,
                vec![
                    (
                        "AZ",
                        "az.itemized_deductions.zero_assumed",
                        Some("state_facts.AZ.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "CA",
                        "ca.itemized_deductions.zero_assumed",
                        Some("state_facts.CA.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "MI",
                        "mi.city_income_tax_not_included",
                        None,
                        &text("not_included")
                    ),
                    (
                        "MI",
                        "mi.schedule_1.line_10.us_obligation_interest_taxed",
                        Some("state_facts.MI.subtractions"),
                        &text("taxed"),
                    ),
                    (
                        "MS",
                        "ms.itemized_deductions.zero_assumed",
                        Some("state_facts.MS.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "NC",
                        "nc.itemized_deductions.zero_assumed",
                        Some("state_facts.NC.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "NY",
                        "ny.it201.city_resident_tax_not_included",
                        None,
                        &text("not_included")
                    ),
                    (
                        "NY",
                        "ny.it201.line_21.no_414h_contributions",
                        Some("state_facts.NY.public_employee_414h_contributions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "NY",
                        "ny.itemized_deductions.zero_assumed",
                        Some("state_facts.NY.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "OR",
                        "or.itemized_deductions.zero_assumed",
                        Some("state_facts.OR.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                    (
                        "PA",
                        "pa.pa_40.line_1a.federal_wages",
                        Some("state_facts.PA.state_wages"),
                        &text("w2_box_1"),
                    ),
                    (
                        "VA",
                        "va.itemized_deductions.zero_assumed",
                        Some("state_facts.VA.itemized_deductions"),
                        &ReportValue::Integer(0),
                    ),
                ],
                "{year}"
            );
            let ny = &manifest.forms["NY"].reported_when[1];
            assert_eq!(
                ny.condition,
                ReportCondition::All(vec![
                    ReportCondition::Nonzero("wages".into()),
                    ReportCondition::Not(Box::new(ReportCondition::StatePresent(
                        "public_employee_414h_contributions".into()
                    ))),
                ])
            );
        }
    }

    #[test]
    fn rejects_malformed_pairs_duplicates_bindings_and_conditions() {
        let (graph_str, _, graph, base) = load_shipped_pair(2025);
        let actual_sha = sha256_hex(graph_str.as_bytes());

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
            ("nonnegative_on_count_concept", |v| {
                find_concept_mut(v, "dependent-count")["nonnegative_public_amount"] = json!(true);
            }),
            ("nonnegative_concept_declared_false", |v| {
                find_concept_mut(v, "tax-exempt-interest")["nonnegative_public_amount"] =
                    json!(false);
            }),
            ("no_tax_overlap_with_declared_form", |v| {
                v["inventory"].as_array_mut().unwrap().push(json!({
                    "form": "nj_notax",
                    "no_individual_income_tax": [
                        {"statement": "bogus", "node": "nj_notax_L1"}
                    ]
                }));
            }),
            ("concept_unrecognized_unit", |v| {
                v["concepts"][0]["unit"] = json!("unrecognized");
            }),
            ("concept_unit_incompatible_with_bound_fact", |v| {
                let wages = v["concepts"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|c| c["id"] == "wages")
                    .unwrap();
                wages["unit"] = json!("Boolean");
            }),
            ("all_zero_graph_sha256", |v| {
                v["graph_sha256"] = json!("0".repeat(64));
            }),
            ("relabel_nj_jurisdiction_to_ct", |v| {
                let nj = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NJ")
                    .unwrap();
                nj["jurisdiction"] = json!("CT");
            }),
            ("redirect_output_to_input_fact", |v| {
                let nj = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NJ")
                    .unwrap();
                let wages_node = nj["facts"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .find(|x| x["field"] == "state_wages")
                    .unwrap()["node"]
                    .clone();
                nj["outputs"][0]["node"] = wages_node;
            }),
            ("unknown_top_level_section", |v| {
                v["federal_conventions"] = json!([]);
            }),
            ("missing_derivations_section", |v| {
                v.as_object_mut().unwrap().remove("derivations");
            }),
            ("missing_federal_section", |v| {
                v.as_object_mut().unwrap().remove("federal");
            }),
            ("unknown_federal_write_rule", |v| {
                v["federal"]["write"] = json!("always");
            }),
            ("unknown_federal_section_key", |v| {
                v["federal"]["reports"] = json!([]);
            }),
            ("federal_reported_when_reads_state_fact", |v| {
                v["federal"]["reported_when"][0]["when"] =
                    json!({"not": {"state_present": "state_wages"}});
            }),
            ("federal_reported_when_input_not_a_field", |v| {
                v["federal"]["reported_when"][1]["input"] =
                    json!("state_facts.NY.num_ctc_dependents");
            }),
            ("federal_reported_when_duplicate_id", |v| {
                let id = v["federal"]["reported_when"][0]["id"].clone();
                v["federal"]["reported_when"][1]["id"] = id;
            }),
            ("federal_reported_when_unknown_key", |v| {
                v["federal"]["reported_when"][0]["state"] = json!(null);
            }),
            ("federal_reported_when_positive_extra_key", |v| {
                v["federal"]["reported_when"][0]["when"] =
                    json!({"positive": {"concept": "wages", "strict": true}});
            }),
            ("federal_reported_when_positive_derived", |v| {
                v["federal"]["reported_when"][0]["when"] =
                    json!({"positive": {"concept": "ctc-qualifying-children"}});
            }),
            ("federal_reported_when_positive_boolean", |v| {
                v["federal"]["reported_when"][0]["when"] =
                    json!({"positive": {"concept": "filer-blind"}});
            }),
            ("federal_reported_when_nested_positive_boolean", |v| {
                v["federal"]["reported_when"][1]["when"] = json!({"all": [
                    {"positive": {"concept": "dependent-count"}},
                    {"not": {"positive": {"concept": "spouse-blind"}}}
                ]});
            }),
            ("state_reported_when_positive_boolean", |v| {
                let forms = v["forms"].as_array_mut().unwrap();
                let ny = forms
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NY")
                    .unwrap();
                ny["reported_when"][0]["when"] =
                    json!({"any": [{"positive": {"concept": "filer-blind"}}]});
            }),
            ("reported_value_beyond_binary64_integers", |v| {
                v["federal"]["reported_when"][0]["value"] = json!(9_007_199_254_740_992_i64);
            }),
            ("reported_value_negative_beyond_binary64_integers", |v| {
                v["federal"]["reported_when"][0]["value"] = json!(-9_007_199_254_740_992_i64);
            }),
            ("federal_invariant_unknown_operator", |v| {
                v["federal"]["invariants"][0]["predicates"][0]["op"] = json!("lt");
            }),
            ("federal_invariant_node_operand", |v| {
                v["federal"]["invariants"][0]["predicates"][0]["left"] =
                    json!({"node": "us_form_8812_L1_num_qualifying_children"});
            }),
            ("federal_invariant_money_operand", |v| {
                v["federal"]["invariants"][0]["predicates"][0]["right"] =
                    json!({"concept": "wages"});
            }),
            ("federal_invariant_derived_operand", |v| {
                v["federal"]["invariants"][0]["predicates"][0]["right"] =
                    json!({"concept": "ctc-other-dependents"});
            }),
            ("federal_invariant_when_present_not_a_count", |v| {
                v["federal"]["invariants"][0]["when_present"] = json!(["wages"]);
            }),
            ("federal_invariant_when_true", |v| {
                v["federal"]["invariants"][0]["when_true"] = json!(["eitc-eligibility"]);
            }),
            ("federal_invariant_unknown_key", |v| {
                v["federal"]["invariants"][0]["field"] = json!("num_ctc_dependents");
            }),
            ("federal_invariant_no_predicates", |v| {
                v["federal"]["invariants"][0]["predicates"] = json!([]);
            }),
            ("federal_invariant_no_statuses", |v| {
                v["federal"]["invariants"][0]["statuses"] = json!([]);
            }),
            ("federal_invariant_unknown_status", |v| {
                v["federal"]["invariants"][0]["statuses"][0] = json!("Joint");
            }),
            ("federal_invariant_duplicate_id", |v| {
                let invariant = v["federal"]["invariants"][0].clone();
                v["federal"]["invariants"]
                    .as_array_mut()
                    .unwrap()
                    .push(invariant);
            }),
            ("missing_federal_invariants", |v| {
                v["federal"].as_object_mut().unwrap().remove("invariants");
            }),
            ("missing_federal_reported_when", |v| {
                v["federal"]
                    .as_object_mut()
                    .unwrap()
                    .remove("reported_when");
            }),
            ("missing_form_reported_when", |v| {
                form_mut(v, "NY")
                    .as_object_mut()
                    .unwrap()
                    .remove("reported_when");
            }),
            ("reported_when_unknown_key", |v| {
                reported_mut(v, "NY", 0)["scope"] = json!("NY");
            }),
            ("reported_when_bool_value", |v| {
                reported_mut(v, "NY", 1)["value"] = json!(false);
            }),
            ("reported_when_float_value", |v| {
                reported_mut(v, "NY", 1)["value"] = json!(0.5);
            }),
            ("reported_when_empty_text_value", |v| {
                reported_mut(v, "NY", 0)["value"] = json!(" ");
            }),
            ("reported_when_empty_message", |v| {
                reported_mut(v, "NY", 0)["message"] = json!("");
            }),
            ("reported_when_always_false", |v| {
                reported_mut(v, "NY", 0)["when"] = json!({"always": false});
            }),
            ("reported_when_true_amount", |v| {
                reported_mut(v, "NY", 1)["when"] = json!({"state_true": "itemized_deductions"});
            }),
            ("reported_when_empty_all", |v| {
                reported_mut(v, "NY", 1)["when"] = json!({"all": []});
            }),
            ("reported_when_empty_any", |v| {
                reported_mut(v, "MI", 1)["when"]["all"][0] = json!({"any": []});
            }),
            ("reported_when_unknown_condition", |v| {
                reported_mut(v, "NY", 1)["when"] = json!({"status_in": ["Single"]});
            }),
            ("reported_when_two_condition_keys", |v| {
                reported_mut(v, "NY", 0)["when"] = json!({"always": true, "present": "wages"});
            }),
            ("reported_when_nonzero_unknown_key", |v| {
                reported_mut(v, "NY", 1)["when"]["all"][0] =
                    json!({"nonzero": {"concept": "wages", "scale": 2}});
            }),
            ("reported_when_unknown_concept", |v| {
                reported_mut(v, "NY", 1)["when"]["all"][0] =
                    json!({"nonzero": {"concept": "salary"}});
            }),
            ("reported_when_derived_concept", |v| {
                reported_mut(v, "NY", 1)["when"]["all"][0] =
                    json!({"present": "ctc-qualifying-children"});
            }),
            ("reported_when_object_concept", |v| {
                reported_mut(v, "NY", 1)["when"]["all"][0] =
                    json!({"nonzero": {"concept": "federal-itemized"}});
            }),
            ("reported_when_foreign_state_fact", |v| {
                reported_mut(v, "NY", 1)["when"]["all"][1] =
                    json!({"not": {"state_present": "state_wages"}});
            }),
            ("reported_when_input_foreign_jurisdiction", |v| {
                reported_mut(v, "NY", 1)["input"] =
                    json!("state_facts.PA.public_employee_414h_contributions");
            }),
            ("reported_when_input_unknown_field", |v| {
                reported_mut(v, "NY", 1)["input"] = json!("state_facts.NY.pension");
            }),
            ("reported_when_duplicate_id", |v| {
                let id = reported_mut(v, "NY", 0)["id"].clone();
                reported_mut(v, "NY", 1)["id"] = id;
            }),
            ("reported_when_id_shared_with_line_convention", |v| {
                let id = form_mut(v, "NY")["line_conventions"][0]["id"].clone();
                reported_mut(v, "NY", 0)["id"] = id;
            }),
            ("unknown_federal_fact_kind", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["kind"] = json!("state");
            }),
            ("unknown_federal_fact_field", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["reports"] = json!([]);
            }),
            ("federal_bound_fact_names_derivation", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["derivation"] =
                    json!("federal.deduction-choice");
            }),
            ("federal_node_not_an_input", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["node"] = json!("us_1040_L11_agi");
            }),
            ("federal_node_missing_from_graph", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["node"] = json!("us_1040_Nonexistent");
            }),
            ("federal_node_foreign_to_form", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["form"] = json!("us_form_8959");
            }),
            ("federal_fact_on_state_form", |v| {
                let fact = federal_fact_mut(v, "us_1040_L1a_wages");
                fact["form"] = json!("nj_1040");
                fact["node"] = json!("nj_1040_Filer62");
            }),
            ("federal_node_bound_twice", |v| {
                let facts = v["federal"]["facts"].as_array_mut().unwrap();
                let duplicate = facts[0].clone();
                facts.push(duplicate);
            }),
            ("federal_unknown_concept", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["concept"] = json!("made-up");
            }),
            ("federal_object_concept", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["concept"] = json!("federal-itemized");
            }),
            ("federal_unit_incompatible_with_concept", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["unit"] = json!("Count");
            }),
            ("federal_derived_fact_names_concept_derivation", |v| {
                federal_fact_mut(v, "us_1040_DeductionChoice")["derivation"] =
                    json!("ctc-other-dependents");
            }),
            ("federal_derived_fact_unit_mismatch", |v| {
                federal_fact_mut(v, "us_1040_DeductionChoice")["unit"] = json!("Count");
            }),
            ("federal_policy_not_absent_zero", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["policies"][0] =
                    json!({"status": "Single", "absence": "required"});
            }),
            ("federal_policy_missing_status", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["policies"]
                    .as_array_mut()
                    .unwrap()
                    .pop();
            }),
            ("federal_fact_without_python_surface", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["surfaces"] = json!(["Raw"]);
            }),
            ("federal_fact_whole_dollars", |v| {
                federal_fact_mut(v, "us_1040_L1a_wages")["whole_dollars"] = json!(true);
            }),
            ("federal_inventory_count_mismatch", |v| {
                let row = v["inventory"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|r| r["form"] == "us_1040")
                    .unwrap();
                row["bound"] = json!(row["bound"].as_u64().unwrap() + 1);
            }),
            ("federal_inventory_derived_mismatch", |v| {
                let row = v["inventory"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|r| r["form"] == "us_form_6251")
                    .unwrap();
                row.as_object_mut().unwrap().remove("derived");
            }),
            ("federal_form_in_state_forms", |v| {
                let mut form = v["forms"][0].clone();
                form["form"] = json!("us_1040");
                form["jurisdiction"] = json!("US");
                v["forms"].as_array_mut().unwrap().push(form);
            }),
            ("unknown_derivation_kind", |v| {
                derivation_mut(v, "ctc-other-dependents")["kind"] = json!("formula");
            }),
            ("unknown_derivation_field", |v| {
                derivation_mut(v, "ctc-other-dependents")["reports"] = json!([]);
            }),
            ("unknown_quantity_tag", |v| {
                derivation_mut(v, "ctc-other-dependents")["value"] = json!({"product": []});
            }),
            ("quantity_with_two_tags", |v| {
                derivation_mut(v, "ctc-other-dependents")["value"] =
                    json!({"integer": 1, "concept": "wages"});
            }),
            ("unknown_condition_tag", |v| {
                derivation_mut(v, "eitc-qualifying-children")["value"]["if"]["when"] =
                    json!({"any": []});
            }),
            ("unknown_if_field", |v| {
                derivation_mut(v, "eitc-qualifying-children")["value"]["if"]["unless"] =
                    json!({"present": "wages"});
            }),
            ("derivation_reads_unknown_concept", |v| {
                derivation_mut(v, "ctc-other-dependents")["value"] = json!({"concept": "made-up"});
            }),
            ("derivation_reads_object_concept", |v| {
                derivation_mut(v, "ctc-other-dependents")["value"] =
                    json!({"concept": "federal-itemized"});
            }),
            ("derivation_unknown_component_part", |v| {
                derivation_mut(v, "itemized-deductions")["value"]["coalesce"][0] =
                    json!({"component": ["federal-itemized", "charity"]});
            }),
            ("derivation_component_of_scalar_concept", |v| {
                derivation_mut(v, "itemized-deductions")["value"]["coalesce"][0] =
                    json!({"component": ["wages", "regular_tax"]});
            }),
            ("case_missing_election", |v| {
                derivation_mut(v, "federal.deduction-choice")["value"]["case"]["values"]
                    .as_object_mut()
                    .unwrap()
                    .remove("Auto");
            }),
            ("case_extra_election", |v| {
                derivation_mut(v, "federal.deduction-choice")["value"]["case"]["values"]["Both"] =
                    json!(2);
            }),
            ("case_unknown_context", |v| {
                derivation_mut(v, "federal.deduction-choice")["value"]["case"]["context"] =
                    json!("filing_status");
            }),
            ("derivation_cycle", |v| {
                derivation_mut(v, "ctc-qualifying-children")["value"] =
                    json!({"concept": "ctc-other-dependents"});
            }),
            ("derived_concept_reads_itself", |v| {
                derivation_mut(v, "ctc-other-dependents")["value"] =
                    json!({"concept": "ctc-other-dependents"});
            }),
            ("normalize_of_derived_concept", |v| {
                derivation_mut(v, "ctc-other-dependents")["kind"] = json!("normalize");
            }),
            ("derived_concept_of_base_concept", |v| {
                derivation_mut(v, "ordinary-dividends")["kind"] = json!("concept");
            }),
            ("derivation_unit_incompatible_with_concept", |v| {
                derivation_mut(v, "ctc-other-dependents")["unit"] = json!("Dollars");
            }),
            ("internal_derivation_is_a_concept", |v| {
                let derivations = v["derivations"].as_array_mut().unwrap();
                let mut copy = derivations[0].clone();
                copy["id"] = json!("wages");
                copy["kind"] = json!("internal");
                derivations.push(copy);
            }),
            ("derivation_reads_internal", |v| {
                derivation_mut(v, "ctc-other-dependents")["value"] =
                    json!({"concept": "federal.deduction-choice"});
            }),
            ("duplicate_derivation_id", |v| {
                let derivations = v["derivations"].as_array_mut().unwrap();
                let copy = derivations[0].clone();
                derivations.push(copy);
            }),
            ("presence_of_derived_concept", |v| {
                derivation_mut(v, "eitc-qualifying-children")["value"]["if"]["when"] =
                    json!({"present": "ctc-qualifying-children"});
            }),
            ("truth_of_non_boolean_concept", |v| {
                derivation_mut(v, "eitc-qualifying-children")["value"]["if"]["when"] =
                    json!({"true": "wages"});
            }),
            ("status_in_unknown_status", |v| {
                derivation_mut(v, "se-filer-ss-wages")["value"]["if"]["else"]["if"]["when"]
                    ["all"][1] = json!({"not": {"status_in": ["Married"]}});
            }),
            ("omit_nj_medical_expense_deduction", |v| {
                let nj_facts = v["forms"]
                    .as_array_mut()
                    .unwrap()
                    .iter_mut()
                    .find(|f| f["jurisdiction"] == "NJ")
                    .unwrap()["facts"]
                    .as_array_mut()
                    .unwrap();
                let idx = nj_facts
                    .iter()
                    .position(|x| x["field"] == "medical_expense_deduction")
                    .unwrap();
                nj_facts.remove(idx);
            }),
        ];

        for &(label, mutate) in cases {
            let mut mutated = base.clone();
            mutate(&mut mutated);
            let serialized = serde_json::to_string(&mutated).unwrap();
            let err = validate_manifest_against_graph(&graph, &actual_sha, &serialized)
                .expect_err(&format!("expected rejection for mutation {label}"));
            assert!(
                !err.to_string().is_empty(),
                "empty error message for mutation {label}"
            );
            if label.ends_with("positive_boolean") {
                assert!(
                    err.to_string().contains("as positive"),
                    "mutation {label} refused for another reason: {err}"
                );
            }
        }
    }
}
