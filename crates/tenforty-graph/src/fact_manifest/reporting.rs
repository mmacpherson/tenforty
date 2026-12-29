//! Assumptions reported from the request alone (`forms[].reported_when` and
//! `federal.reported_when`), and the federal bounds on the request's own
//! counts (`federal.invariants`), manifest version 4.
//!
//! Each reported entry names the record Python writes (id, input path, value,
//! text) and a closed condition on the request: a concept's normalized value,
//! a concept's raw presence, or (on a state form only) whether the caller
//! supplied a state fact or explicitly set a Boolean fact to true.

use super::{
    parse_status, ConceptMeaning, ConceptUnit, ManifestError, ValidatedConcept, COMPONENT_PARTS,
};
use crate::fact::FactUnit;
use crate::graph::FilingStatus;
use serde::Deserialize;
use std::collections::{BTreeMap, HashMap, HashSet};

/// Integers a reader can hold exactly as a binary64 number.
const INTEGER_SAFE_BOUND: i64 = 1 << 53;

#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(untagged)]
pub(crate) enum ReportValue {
    Text(String),
    Integer(i64),
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct RawReportedWhen {
    id: String,
    input: String,
    value: ReportValue,
    message: String,
    when: RawReportCondition,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawConceptRef {
    concept: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
enum RawReportCondition {
    Always(bool),
    ForcedItemized(bool),
    All(Vec<RawReportCondition>),
    Any(Vec<RawReportCondition>),
    Not(Box<RawReportCondition>),
    Nonzero(RawConceptRef),
    Positive(RawConceptRef),
    Present(String),
    StatePresent(String),
    StateTrue(String),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ReportCondition {
    Always,
    ForcedItemized,
    All(Vec<ReportCondition>),
    Any(Vec<ReportCondition>),
    Not(Box<ReportCondition>),
    Nonzero(String),
    Positive(String),
    Present(String),
    StatePresent(String),
    StateTrue(String),
}

#[derive(Debug, Clone)]
pub(crate) struct ValidatedReportedWhen {
    pub(crate) id: String,
    #[allow(dead_code)]
    pub(crate) input: Option<String>,
    #[allow(dead_code)]
    pub(crate) value: ReportValue,
    pub(crate) condition: ReportCondition,
    #[allow(dead_code)]
    pub(crate) message: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct RawInputInvariant {
    id: String,
    statuses: Vec<String>,
    when_present: Vec<String>,
    when_true: Vec<String>,
    predicates: Vec<RawInputComparison>,
    message: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawInputComparison {
    left: RawConceptRef,
    op: InputOp,
    right: RawConceptRef,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum InputOp {
    Le,
}

/// A federal bound on the request's own counts, checked on the raw values
/// before any derivation; an omitted operand reads 0.
#[derive(Debug, Clone)]
pub(crate) struct ValidatedInputInvariant {
    #[allow(dead_code)]
    pub(crate) id: String,
    pub(crate) statuses: Vec<FilingStatus>,
    pub(crate) when_present: Vec<String>,
    pub(crate) predicates: Vec<(String, InputOp, String)>,
    #[allow(dead_code)]
    pub(crate) message: String,
}

/// Where a reported entry is declared: a state form with its state facts,
/// or the federal section, which may not read state facts.
struct Scope<'a> {
    owner: String,
    concepts: &'a BTreeMap<String, ValidatedConcept>,
    state_fields: Option<&'a HashMap<&'a str, FactUnit>>,
    state_prefix: String,
}

fn is_object_concept(id: &str) -> bool {
    COMPONENT_PARTS.iter().any(|(c, _)| *c == id)
}

impl Scope<'_> {
    fn request_concept(&self, id: &str) -> Result<(), ManifestError> {
        let concept = self.concepts.get(id).ok_or_else(|| {
            ManifestError::InvalidReference(format!(
                "reported_when in {} names unknown concept {id:?}",
                self.owner
            ))
        })?;
        if concept.meaning == ConceptMeaning::Derived || is_object_concept(id) {
            return Err(ManifestError::ConditionError(format!(
                "reported_when in {} reads concept {id:?}, which the caller does not supply as a value",
                self.owner
            )));
        }
        Ok(())
    }

    fn group(
        &self,
        name: &str,
        items: Vec<RawReportCondition>,
    ) -> Result<Vec<ReportCondition>, ManifestError> {
        if items.is_empty() {
            return Err(ManifestError::ConditionError(format!(
                "empty {name} in reported_when of {}",
                self.owner
            )));
        }
        items.into_iter().map(|c| self.condition(c)).collect()
    }

    fn condition(&self, raw: RawReportCondition) -> Result<ReportCondition, ManifestError> {
        Ok(match raw {
            RawReportCondition::Always(true) => ReportCondition::Always,
            RawReportCondition::ForcedItemized(true) => ReportCondition::ForcedItemized,
            RawReportCondition::ForcedItemized(false) => {
                return Err(ManifestError::ConditionError(format!(
                    "reported_when in {} declares forced_itemized: false",
                    self.owner
                )));
            }
            RawReportCondition::Always(false) => {
                return Err(ManifestError::ConditionError(format!(
                    "reported_when in {} declares always: false",
                    self.owner
                )));
            }
            RawReportCondition::All(items) => ReportCondition::All(self.group("all", items)?),
            RawReportCondition::Any(items) => ReportCondition::Any(self.group("any", items)?),
            RawReportCondition::Not(inner) => {
                ReportCondition::Not(Box::new(self.condition(*inner)?))
            }
            RawReportCondition::Nonzero(RawConceptRef { concept }) => {
                self.request_concept(&concept)?;
                ReportCondition::Nonzero(concept)
            }
            RawReportCondition::Positive(RawConceptRef { concept }) => {
                self.request_concept(&concept)?;
                if self.concepts[&concept].unit == ConceptUnit::Boolean {
                    return Err(ManifestError::UnitMismatch(format!(
                        "reported_when in {} reads Boolean {concept:?} as positive",
                        self.owner
                    )));
                }
                ReportCondition::Positive(concept)
            }
            RawReportCondition::Present(concept) => {
                self.request_concept(&concept)?;
                ReportCondition::Present(concept)
            }
            RawReportCondition::StateTrue(field) => {
                if self
                    .state_fields
                    .and_then(|fields| fields.get(field.as_str()))
                    != Some(&FactUnit::Bool)
                {
                    return Err(ManifestError::UnitMismatch(format!(
                        "reported_when in {} requires a Boolean state fact {field:?}",
                        self.owner
                    )));
                }
                ReportCondition::StateTrue(field)
            }
            RawReportCondition::StatePresent(field) => {
                let Some(state_fields) = self.state_fields else {
                    return Err(ManifestError::ConditionError(format!(
                        "federal reported_when reads state fact {field:?}"
                    )));
                };
                if !state_fields.contains_key(field.as_str()) {
                    return Err(ManifestError::InvalidReference(format!(
                        "reported_when in {} names unknown state fact {field:?}",
                        self.owner
                    )));
                }
                ReportCondition::StatePresent(field)
            }
        })
    }

    fn input(&self, id: &str, input: String) -> Result<Option<String>, ManifestError> {
        if input.is_empty() {
            return Ok(None);
        }
        let owned = match self.state_fields {
            Some(state_fields) => input
                .strip_prefix(&self.state_prefix)
                .is_some_and(|field| state_fields.contains_key(field)),
            None => self.concepts.values().any(|c| c.field == input),
        };
        if !owned {
            return Err(ManifestError::InvalidReference(format!(
                "reported_when {id:?} input {input:?} is not an input of {}",
                self.owner
            )));
        }
        Ok(Some(input))
    }

    fn entries(
        &self,
        raw: Vec<RawReportedWhen>,
    ) -> Result<Vec<ValidatedReportedWhen>, ManifestError> {
        raw.into_iter()
            .map(|entry| {
                if entry.id.trim().is_empty() || entry.message.trim().is_empty() {
                    return Err(ManifestError::MetadataMismatch(format!(
                        "reported_when in {} requires non-empty id and message",
                        self.owner
                    )));
                }
                let valid_value = match &entry.value {
                    ReportValue::Text(t) => !t.trim().is_empty(),
                    ReportValue::Integer(n) => n.unsigned_abs() < INTEGER_SAFE_BOUND.unsigned_abs(),
                };
                if !valid_value {
                    return Err(ManifestError::MetadataMismatch(format!(
                        "reported_when {:?} records an empty or unsafe value",
                        entry.id
                    )));
                }
                Ok(ValidatedReportedWhen {
                    input: self.input(&entry.id, entry.input)?,
                    condition: self.condition(entry.when)?,
                    id: entry.id,
                    value: entry.value,
                    message: entry.message,
                })
            })
            .collect()
    }
}

/// Validate a form's `reported_when` entries against the concept catalogue
/// and the form's own state facts.
pub(super) fn validate_reported_when(
    raw: Vec<RawReportedWhen>,
    form: &str,
    jurisdiction: &str,
    concepts: &BTreeMap<String, ValidatedConcept>,
    state_fields: &HashMap<&str, FactUnit>,
) -> Result<Vec<ValidatedReportedWhen>, ManifestError> {
    Scope {
        owner: format!("form {form:?}"),
        concepts,
        state_fields: Some(state_fields),
        state_prefix: format!("state_facts.{jurisdiction}."),
    }
    .entries(raw)
}

/// Validate `federal.reported_when`: request conditions only, an input path
/// that is a public field, and ids unique.
pub(super) fn validate_federal_reported_when(
    raw: Vec<RawReportedWhen>,
    concepts: &BTreeMap<String, ValidatedConcept>,
) -> Result<Vec<ValidatedReportedWhen>, ManifestError> {
    let entries = Scope {
        owner: "federal".into(),
        concepts,
        state_fields: None,
        state_prefix: String::new(),
    }
    .entries(raw)?;
    let mut ids = HashSet::new();
    for entry in &entries {
        if !ids.insert(entry.id.as_str()) {
            return Err(ManifestError::Duplicate(format!(
                "federal reported assumption id {:?} declared twice",
                entry.id
            )));
        }
    }
    Ok(entries)
}

fn count_concept(
    concepts: &BTreeMap<String, ValidatedConcept>,
    id: &str,
) -> Result<(), ManifestError> {
    let concept = concepts.get(id).ok_or_else(|| {
        ManifestError::InvalidReference(format!("federal invariant names unknown concept {id:?}"))
    })?;
    if concept.unit != ConceptUnit::NumberOfPeople
        || concept.meaning == ConceptMeaning::Derived
        || is_object_concept(id)
    {
        return Err(ManifestError::UnitMismatch(format!(
            "federal invariant reads {id:?}, which is not a supplied count"
        )));
    }
    Ok(())
}

/// Validate `federal.invariants`: bounds between supplied counts, on named
/// statuses, with no truth guard.
pub(super) fn validate_federal_invariants(
    raw: Vec<RawInputInvariant>,
    concepts: &BTreeMap<String, ValidatedConcept>,
) -> Result<Vec<ValidatedInputInvariant>, ManifestError> {
    let mut ids = HashSet::new();
    raw.into_iter()
        .map(|inv| {
            if inv.id.trim().is_empty() || inv.message.trim().is_empty() {
                return Err(ManifestError::MetadataMismatch(
                    "federal invariant requires non-empty id and message".into(),
                ));
            }
            if !ids.insert(inv.id.clone()) {
                return Err(ManifestError::Duplicate(format!(
                    "federal invariant {:?} declared twice",
                    inv.id
                )));
            }
            if !inv.when_true.is_empty() {
                return Err(ManifestError::ConditionError(format!(
                    "federal invariant {:?} declares when_true",
                    inv.id
                )));
            }
            if inv.statuses.is_empty() || inv.predicates.is_empty() {
                return Err(ManifestError::ConditionError(format!(
                    "federal invariant {:?} needs statuses and predicates",
                    inv.id
                )));
            }
            let mut statuses = Vec::with_capacity(inv.statuses.len());
            for label in &inv.statuses {
                let status = parse_status(label)?;
                if statuses.contains(&status) {
                    return Err(ManifestError::Duplicate(format!(
                        "federal invariant {:?} repeats status {label:?}",
                        inv.id
                    )));
                }
                statuses.push(status);
            }
            for concept in &inv.when_present {
                count_concept(concepts, concept)?;
            }
            let predicates = inv
                .predicates
                .into_iter()
                .map(|p| {
                    count_concept(concepts, &p.left.concept)?;
                    count_concept(concepts, &p.right.concept)?;
                    Ok((p.left.concept, p.op, p.right.concept))
                })
                .collect::<Result<_, ManifestError>>()?;
            Ok(ValidatedInputInvariant {
                id: inv.id,
                statuses,
                when_present: inv.when_present,
                predicates,
                message: inv.message,
            })
        })
        .collect()
}
