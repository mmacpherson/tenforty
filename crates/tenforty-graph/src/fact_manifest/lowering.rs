//! Federal input lowering declared in the manifest (manifest version 4).
//!
//! `derivations` holds the closed expressions that compute derived and
//! normalized concepts and internal federal quantities; `federal.facts` binds
//! each federal graph input to a concept or an internal derivation. Every
//! tagged enum here refuses an unknown tag, and validation refuses what a
//! reader could otherwise only ignore.

use super::{
    check_owned_by_form, parse_status, project_policy_rule, ConceptMeaning, ConceptUnit,
    FactSurface, ManifestError, RawPolicy, ValidatedConcept,
};
use crate::fact::{Absence, FactUnit};
use crate::graph::{FilingStatus, Graph, NodeId, Op};
use serde::Deserialize;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

/// The deduction elections a `case` on `standard_or_itemized` must cover.
pub(crate) const DEDUCTION_ELECTIONS: [&str; 3] = ["Auto", "Standard", "Itemized"];

const DEDUCTION_CONTEXT: &str = "standard_or_itemized";

/// Concepts supplied as an object, with their parts.
pub(crate) const COMPONENT_PARTS: &[(&str, &[&str])] =
    &[("federal-itemized", &["regular_tax", "amt"])];

const ALL_STATUSES: [FilingStatus; 5] = [
    FilingStatus::Single,
    FilingStatus::MarriedJoint,
    FilingStatus::MarriedSeparate,
    FilingStatus::HeadOfHousehold,
    FilingStatus::QualifyingWidow,
];

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum DerivationKind {
    Concept,
    Normalize,
    Internal,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct RawDerivation {
    id: String,
    kind: DerivationKind,
    unit: FactUnit,
    value: RawQuantity,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
enum RawQuantity {
    Concept(String),
    Component((String, String)),
    Integer(i64),
    Subtract(Box<(RawQuantity, RawQuantity)>),
    Max(Vec<RawQuantity>),
    Coalesce(Vec<RawQuantity>),
    If(Box<RawIf>),
    Case(RawCase),
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawIf {
    when: RawCondition,
    then: RawQuantity,
    #[serde(rename = "else")]
    otherwise: RawQuantity,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawCase {
    context: String,
    values: BTreeMap<String, i64>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
enum RawCondition {
    Present(String),
    True(String),
    Nonzero(Box<RawQuantity>),
    StatusIn(Vec<String>),
    All(Vec<RawCondition>),
    Not(Box<RawCondition>),
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct RawFederal {
    write: RawWriteRule,
    facts: Vec<RawFederalFact>,
    reported_when: Vec<serde_json::Value>,
    invariants: Vec<serde_json::Value>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum RawWriteRule {
    Nonzero,
}

#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
enum RawFederalFact {
    Bound {
        form: String,
        node: String,
        concept: String,
        unit: FactUnit,
        surfaces: Vec<FactSurface>,
        policies: Vec<RawPolicy>,
        whole_dollars: bool,
        description: String,
        #[allow(dead_code)]
        source: serde_json::Value,
    },
    Derived {
        form: String,
        node: String,
        derivation: String,
        unit: FactUnit,
        surfaces: Vec<FactSurface>,
        policies: Vec<RawPolicy>,
        whole_dollars: bool,
        description: String,
        #[allow(dead_code)]
        source: serde_json::Value,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Quantity {
    Concept(String),
    Component(String, String),
    Integer(i64),
    Subtract(Box<Quantity>, Box<Quantity>),
    Max(Vec<Quantity>),
    Coalesce(Vec<Quantity>),
    If(Box<Condition>, Box<Quantity>, Box<Quantity>),
    DeductionCase(BTreeMap<String, i64>),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Condition {
    Present(String),
    True(String),
    Nonzero(Box<Quantity>),
    StatusIn(Vec<FilingStatus>),
    All(Vec<Condition>),
    Not(Box<Condition>),
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedDerivation {
    pub(crate) id: String,
    pub(crate) kind: DerivationKind,
    pub(crate) unit: FactUnit,
    pub(crate) value: Quantity,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum FederalSource {
    Concept(String),
    Derivation(String),
}

#[derive(Debug, Clone)]
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) struct FederalFact {
    pub(crate) form: String,
    pub(crate) node_name: String,
    pub(crate) node_id: NodeId,
    pub(crate) unit: FactUnit,
    pub(crate) source: FederalSource,
    pub(crate) surfaces: Vec<FactSurface>,
}

/// Derivations in an order where each reads only values defined before it.
#[derive(Debug, Clone, Default)]
pub(crate) struct DerivationTable {
    pub(crate) ordered: Vec<ValidatedDerivation>,
}

impl DerivationTable {
    pub(crate) fn get(&self, id: &str) -> Option<&ValidatedDerivation> {
        self.ordered.iter().find(|d| d.id == id)
    }

    /// The value a reader of `concept` sees comes from this derivation.
    pub(crate) fn defining(&self, concept: &str) -> Option<&ValidatedDerivation> {
        self.ordered
            .iter()
            .find(|d| d.id == concept && d.kind != DerivationKind::Internal)
    }
}

fn reference(message: String) -> ManifestError {
    ManifestError::InvalidReference(message)
}

fn component_parts(concept: &str) -> Option<&'static [&'static str]> {
    COMPONENT_PARTS
        .iter()
        .find(|(id, _)| *id == concept)
        .map(|(_, parts)| *parts)
}

struct Scope<'a> {
    concepts: &'a BTreeMap<String, ValidatedConcept>,
    context_fields: &'a [String],
}

impl Scope<'_> {
    fn value_concept(&self, id: &str) -> Result<(), ManifestError> {
        if !self.concepts.contains_key(id) {
            return Err(reference(format!(
                "derivation reads unknown concept {id:?}"
            )));
        }
        if component_parts(id).is_some() {
            return Err(reference(format!(
                "derivation reads object concept {id:?} as a value"
            )));
        }
        Ok(())
    }

    fn base_concept(&self, id: &str) -> Result<&ValidatedConcept, ManifestError> {
        let concept = self
            .concepts
            .get(id)
            .ok_or_else(|| reference(format!("condition names unknown concept {id:?}")))?;
        if concept.meaning == ConceptMeaning::Derived && component_parts(id).is_none() {
            return Err(ManifestError::ConditionError(format!(
                "condition tests the presence of derived concept {id:?}"
            )));
        }
        Ok(concept)
    }

    fn quantity(&self, raw: RawQuantity) -> Result<Quantity, ManifestError> {
        Ok(match raw {
            RawQuantity::Concept(id) => {
                self.value_concept(&id)?;
                Quantity::Concept(id)
            }
            RawQuantity::Component((id, part)) => {
                if !self.concepts.contains_key(&id)
                    || !component_parts(&id).is_some_and(|parts| parts.contains(&part.as_str()))
                {
                    return Err(reference(format!("unknown component {id:?}.{part:?}")));
                }
                Quantity::Component(id, part)
            }
            RawQuantity::Integer(n) => Quantity::Integer(n),
            RawQuantity::Subtract(pair) => {
                let (a, b) = *pair;
                Quantity::Subtract(Box::new(self.quantity(a)?), Box::new(self.quantity(b)?))
            }
            RawQuantity::Max(items) => Quantity::Max(self.operands("max", items)?),
            RawQuantity::Coalesce(items) => Quantity::Coalesce(self.operands("coalesce", items)?),
            RawQuantity::If(raw_if) => {
                let RawIf {
                    when,
                    then,
                    otherwise,
                } = *raw_if;
                Quantity::If(
                    Box::new(self.condition(when)?),
                    Box::new(self.quantity(then)?),
                    Box::new(self.quantity(otherwise)?),
                )
            }
            RawQuantity::Case(case) => {
                if case.context != DEDUCTION_CONTEXT
                    || !self.context_fields.iter().any(|f| f == &case.context)
                {
                    return Err(reference(format!(
                        "case reads unknown context {:?}",
                        case.context
                    )));
                }
                let keys: BTreeSet<&str> = case.values.keys().map(String::as_str).collect();
                let expected: BTreeSet<&str> = DEDUCTION_ELECTIONS.into_iter().collect();
                if keys != expected {
                    return Err(ManifestError::ConditionError(format!(
                        "case on {DEDUCTION_CONTEXT} must cover exactly {DEDUCTION_ELECTIONS:?}"
                    )));
                }
                Quantity::DeductionCase(case.values)
            }
        })
    }

    fn operands(
        &self,
        name: &str,
        items: Vec<RawQuantity>,
    ) -> Result<Vec<Quantity>, ManifestError> {
        if items.is_empty() {
            return Err(ManifestError::ConditionError(format!("empty {name}")));
        }
        items.into_iter().map(|q| self.quantity(q)).collect()
    }

    fn condition(&self, raw: RawCondition) -> Result<Condition, ManifestError> {
        Ok(match raw {
            RawCondition::Present(id) => {
                self.base_concept(&id)?;
                Condition::Present(id)
            }
            RawCondition::True(id) => {
                if self.base_concept(&id)?.unit != ConceptUnit::Boolean {
                    return Err(ManifestError::UnitMismatch(format!(
                        "condition true reads non-Boolean concept {id:?}"
                    )));
                }
                Condition::True(id)
            }
            RawCondition::Nonzero(q) => Condition::Nonzero(Box::new(self.quantity(*q)?)),
            RawCondition::StatusIn(labels) => {
                if labels.is_empty() {
                    return Err(ManifestError::ConditionError("empty status_in".into()));
                }
                let mut seen = HashSet::new();
                let mut statuses = Vec::with_capacity(labels.len());
                for label in labels {
                    let status = parse_status(&label)?;
                    if !seen.insert(status) {
                        return Err(ManifestError::Duplicate(format!(
                            "duplicate status {label:?} in status_in"
                        )));
                    }
                    statuses.push(status);
                }
                Condition::StatusIn(statuses)
            }
            RawCondition::All(items) => {
                if items.is_empty() {
                    return Err(ManifestError::ConditionError("empty all".into()));
                }
                Condition::All(
                    items
                        .into_iter()
                        .map(|c| self.condition(c))
                        .collect::<Result<_, _>>()?,
                )
            }
            RawCondition::Not(c) => Condition::Not(Box::new(self.condition(*c)?)),
        })
    }
}

fn quantity_refs<'q>(q: &'q Quantity, out: &mut Vec<&'q str>) {
    match q {
        Quantity::Concept(id) | Quantity::Component(id, _) => out.push(id),
        Quantity::Integer(_) | Quantity::DeductionCase(_) => {}
        Quantity::Subtract(a, b) => {
            quantity_refs(a, out);
            quantity_refs(b, out);
        }
        Quantity::Max(items) | Quantity::Coalesce(items) => {
            items.iter().for_each(|i| quantity_refs(i, out));
        }
        Quantity::If(c, a, b) => {
            condition_refs(c, out);
            quantity_refs(a, out);
            quantity_refs(b, out);
        }
    }
}

fn condition_refs<'q>(c: &'q Condition, out: &mut Vec<&'q str>) {
    match c {
        Condition::Present(id) | Condition::True(id) => out.push(id),
        Condition::Nonzero(q) => quantity_refs(q, out),
        Condition::StatusIn(_) => {}
        Condition::All(items) => items.iter().for_each(|i| condition_refs(i, out)),
        Condition::Not(inner) => condition_refs(inner, out),
    }
}

fn unit_matches(concept: ConceptUnit, unit: FactUnit) -> bool {
    matches!(
        (concept, unit),
        (ConceptUnit::Boolean, FactUnit::Bool)
            | (ConceptUnit::Money, FactUnit::Dollars)
            | (ConceptUnit::NumberOfPeople, FactUnit::Count)
    )
}

/// Validate `derivations` against the concept catalogue and order them so
/// every derivation follows the derivations it reads. A normalization's own
/// id reads the supplied value, so it is not a dependency of itself.
pub(super) fn validate_derivations(
    raw: Vec<RawDerivation>,
    concepts: &BTreeMap<String, ValidatedConcept>,
    context_fields: &[String],
) -> Result<DerivationTable, ManifestError> {
    let mut ids = HashSet::new();
    for d in &raw {
        if d.id.trim().is_empty() || !ids.insert(d.id.clone()) {
            return Err(ManifestError::Duplicate(format!(
                "empty or duplicate derivation id {:?}",
                d.id
            )));
        }
    }
    let scope = Scope {
        concepts,
        context_fields,
    };
    let mut validated = Vec::with_capacity(raw.len());
    for d in raw {
        match d.kind {
            DerivationKind::Concept | DerivationKind::Normalize => {
                let concept = concepts.get(&d.id).ok_or_else(|| {
                    reference(format!(
                        "derivation {:?} defines no catalogue concept",
                        d.id
                    ))
                })?;
                let derived = concept.meaning == ConceptMeaning::Derived;
                if derived != (d.kind == DerivationKind::Concept)
                    || component_parts(&d.id).is_some()
                {
                    return Err(reference(format!(
                        "derivation {:?} of kind {:?} does not match concept meaning {:?}",
                        d.id, d.kind, concept.meaning
                    )));
                }
                if !unit_matches(concept.unit, d.unit) {
                    return Err(ManifestError::UnitMismatch(format!(
                        "derivation {:?} unit {:?} is incompatible with its concept",
                        d.id, d.unit
                    )));
                }
            }
            DerivationKind::Internal => {
                if concepts.contains_key(&d.id) {
                    return Err(reference(format!(
                        "internal derivation {:?} must not be a concept",
                        d.id
                    )));
                }
            }
        }
        validated.push(ValidatedDerivation {
            value: scope.quantity(d.value)?,
            id: d.id,
            kind: d.kind,
            unit: d.unit,
        });
    }
    for d in &validated {
        let mut refs = Vec::new();
        quantity_refs(&d.value, &mut refs);
        if let Some(internal) = refs.iter().find(|r| {
            validated
                .iter()
                .any(|x| x.id == **r && x.kind == DerivationKind::Internal)
        }) {
            return Err(reference(format!(
                "derivation {:?} reads internal derivation {internal:?}",
                d.id
            )));
        }
    }

    let by_id: HashMap<&str, &ValidatedDerivation> =
        validated.iter().map(|d| (d.id.as_str(), d)).collect();
    let mut order: Vec<String> = Vec::with_capacity(validated.len());
    let mut state: HashMap<String, bool> = HashMap::new();
    fn visit(
        id: &str,
        by_id: &HashMap<&str, &ValidatedDerivation>,
        state: &mut HashMap<String, bool>,
        order: &mut Vec<String>,
    ) -> Result<(), ManifestError> {
        match state.get(id) {
            Some(true) => return Ok(()),
            Some(false) => {
                return Err(ManifestError::ConditionError(format!(
                    "derivation cycle through {id:?}"
                )))
            }
            None => {}
        }
        state.insert(id.to_owned(), false);
        let derivation = by_id[id];
        let mut refs = Vec::new();
        quantity_refs(&derivation.value, &mut refs);
        for r in refs {
            let self_read = derivation.kind == DerivationKind::Normalize && r == id;
            if !self_read && by_id.contains_key(r) {
                visit(r, by_id, state, order)?;
            }
        }
        state.insert(id.to_owned(), true);
        order.push(id.to_owned());
        Ok(())
    }
    for d in &validated {
        visit(&d.id, &by_id, &mut state, &mut order)?;
    }
    let mut ordered = Vec::with_capacity(validated.len());
    for id in order {
        ordered.push((*by_id[id.as_str()]).clone());
    }
    Ok(DerivationTable { ordered })
}

type FederalCounts = HashMap<String, (usize, usize)>;

/// Validate `federal`: each fact binds a `us_*` graph input its form owns,
/// once, to a value concept or an internal derivation of the same unit,
/// absent-is-zero on every status. Returns the facts and their count per
/// form as `(bound, derived)`.
pub(super) fn validate_federal<S, T>(
    raw: RawFederal,
    graph: &Graph<S, T>,
    concepts: &BTreeMap<String, ValidatedConcept>,
    table: &DerivationTable,
) -> Result<(Vec<FederalFact>, FederalCounts), ManifestError> {
    let RawWriteRule::Nonzero = raw.write;
    if !raw.reported_when.is_empty() || !raw.invariants.is_empty() {
        return Err(ManifestError::MetadataMismatch(
            "federal.reported_when and federal.invariants are reserved and must be empty".into(),
        ));
    }
    let graph_inputs: HashSet<NodeId> = graph.inputs.iter().copied().collect();
    let mut seen_nodes = HashSet::new();
    let mut counts: FederalCounts = HashMap::new();
    let mut facts = Vec::with_capacity(raw.facts.len());
    for fact in raw.facts {
        let (form, node, source, unit, surfaces, policies, whole_dollars, description) = match fact
        {
            RawFederalFact::Bound {
                form,
                node,
                concept,
                unit,
                surfaces,
                policies,
                whole_dollars,
                description,
                source: _,
            } => (
                form,
                node,
                FederalSource::Concept(concept),
                unit,
                surfaces,
                policies,
                whole_dollars,
                description,
            ),
            RawFederalFact::Derived {
                form,
                node,
                derivation,
                unit,
                surfaces,
                policies,
                whole_dollars,
                description,
                source: _,
            } => (
                form,
                node,
                FederalSource::Derivation(derivation),
                unit,
                surfaces,
                policies,
                whole_dollars,
                description,
            ),
        };
        if !form.starts_with("us_") {
            return Err(reference(format!(
                "federal fact form {form:?} is not federal"
            )));
        }
        check_owned_by_form(&form, &node)?;
        let graph_node = graph
            .node_by_name(&node)
            .ok_or_else(|| reference(format!("federal node {node:?} not found in graph")))?;
        if !matches!(graph_node.op, Op::Input) || !graph_inputs.contains(&graph_node.id) {
            return Err(reference(format!(
                "federal node {node:?} is not a graph input"
            )));
        }
        if !seen_nodes.insert(node.clone()) {
            return Err(ManifestError::Duplicate(format!(
                "federal node {node:?} bound twice"
            )));
        }
        if whole_dollars || description.trim().is_empty() {
            return Err(ManifestError::UnitMismatch(format!(
                "federal fact {node:?} needs a description and whole_dollars=false"
            )));
        }
        let mut seen_surfaces = HashSet::new();
        if surfaces.is_empty()
            || !surfaces.contains(&FactSurface::Python)
            || !surfaces.iter().all(|s| seen_surfaces.insert(*s))
        {
            return Err(ManifestError::MetadataMismatch(format!(
                "federal fact {node:?} surfaces must be distinct and include Python"
            )));
        }
        let mut statuses = HashSet::new();
        for policy in policies {
            let status = parse_status(&policy.status)?;
            let (absence, _) = project_policy_rule(policy.rule)?;
            if !matches!(absence, Absence::Zero) || !statuses.insert(status) {
                return Err(ManifestError::PolicyError(format!(
                    "federal fact {node:?} needs one absent-is-zero policy per status"
                )));
            }
        }
        if statuses != ALL_STATUSES.into_iter().collect() {
            return Err(ManifestError::PolicyError(format!(
                "federal fact {node:?} must cover every filing status"
            )));
        }
        let entry = counts.entry(form.clone()).or_default();
        match &source {
            FederalSource::Concept(concept) => {
                let meta = concepts.get(concept).ok_or_else(|| {
                    reference(format!(
                        "federal fact {node:?} binds unknown concept {concept:?}"
                    ))
                })?;
                if component_parts(concept).is_some() {
                    return Err(reference(format!(
                        "federal fact {node:?} binds object concept {concept:?}"
                    )));
                }
                if !unit_matches(meta.unit, unit) {
                    return Err(ManifestError::UnitMismatch(format!(
                        "federal fact {node:?} unit {unit:?} is incompatible with concept {concept:?}"
                    )));
                }
                if meta.meaning == ConceptMeaning::Derived && table.defining(concept).is_none() {
                    return Err(reference(format!(
                        "federal fact {node:?} binds derived concept {concept:?} with no derivation"
                    )));
                }
                entry.0 += 1;
            }
            FederalSource::Derivation(id) => {
                let derivation = table
                    .get(id)
                    .filter(|d| d.kind == DerivationKind::Internal)
                    .ok_or_else(|| {
                        reference(format!(
                            "federal fact {node:?} names unknown internal derivation {id:?}"
                        ))
                    })?;
                if derivation.unit != unit {
                    return Err(ManifestError::UnitMismatch(format!(
                        "federal fact {node:?} unit {unit:?} != derivation {id:?} unit {:?}",
                        derivation.unit
                    )));
                }
                entry.1 += 1;
            }
        }
        facts.push(FederalFact {
            form,
            node_id: graph_node.id,
            node_name: node,
            unit,
            source,
            surfaces,
        });
    }
    Ok((facts, counts))
}
