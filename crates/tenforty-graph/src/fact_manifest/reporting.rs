//! Assumptions a form reports from the request alone (`forms[].reported_when`,
//! manifest version 4).
//!
//! Each entry names the record Python writes (id, input path, value, text)
//! and a closed condition on the request: a concept's normalized value, a
//! concept's raw presence, or whether the caller supplied one of the form's
//! state facts. The condition reads no graph node.

use super::{ConceptMeaning, ManifestError, ValidatedConcept, COMPONENT_PARTS};
use serde::Deserialize;
use std::collections::{BTreeMap, HashSet};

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
    All(Vec<RawReportCondition>),
    Any(Vec<RawReportCondition>),
    Not(Box<RawReportCondition>),
    Nonzero(RawConceptRef),
    Present(String),
    StatePresent(String),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ReportCondition {
    Always,
    All(Vec<ReportCondition>),
    Any(Vec<ReportCondition>),
    Not(Box<ReportCondition>),
    Nonzero(String),
    Present(String),
    StatePresent(String),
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

struct FormScope<'a> {
    form: &'a str,
    concepts: &'a BTreeMap<String, ValidatedConcept>,
    state_fields: &'a HashSet<&'a str>,
}

impl FormScope<'_> {
    fn request_concept(&self, id: &str) -> Result<(), ManifestError> {
        let concept = self.concepts.get(id).ok_or_else(|| {
            ManifestError::InvalidReference(format!(
                "reported_when in form {:?} names unknown concept {id:?}",
                self.form
            ))
        })?;
        if concept.meaning == ConceptMeaning::Derived
            || COMPONENT_PARTS.iter().any(|(c, _)| *c == id)
        {
            return Err(ManifestError::ConditionError(format!(
                "reported_when in form {:?} reads concept {id:?}, which the caller does not supply as a value",
                self.form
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
                "empty {name} in reported_when of form {:?}",
                self.form
            )));
        }
        items.into_iter().map(|c| self.condition(c)).collect()
    }

    fn condition(&self, raw: RawReportCondition) -> Result<ReportCondition, ManifestError> {
        Ok(match raw {
            RawReportCondition::Always(true) => ReportCondition::Always,
            RawReportCondition::Always(false) => {
                return Err(ManifestError::ConditionError(format!(
                    "reported_when in form {:?} declares always: false",
                    self.form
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
            RawReportCondition::Present(concept) => {
                self.request_concept(&concept)?;
                ReportCondition::Present(concept)
            }
            RawReportCondition::StatePresent(field) => {
                if !self.state_fields.contains(field.as_str()) {
                    return Err(ManifestError::InvalidReference(format!(
                        "reported_when in form {:?} names unknown state fact {field:?}",
                        self.form
                    )));
                }
                ReportCondition::StatePresent(field)
            }
        })
    }
}

/// Validate a form's `reported_when` entries against the concept catalogue
/// and the form's own state facts.
pub(super) fn validate_reported_when(
    raw: Vec<RawReportedWhen>,
    form: &str,
    jurisdiction: &str,
    concepts: &BTreeMap<String, ValidatedConcept>,
    state_fields: &HashSet<&str>,
) -> Result<Vec<ValidatedReportedWhen>, ManifestError> {
    let scope = FormScope {
        form,
        concepts,
        state_fields,
    };
    let prefix = format!("state_facts.{jurisdiction}.");
    raw.into_iter()
        .map(|entry| {
            if entry.id.trim().is_empty() || entry.message.trim().is_empty() {
                return Err(ManifestError::MetadataMismatch(format!(
                    "reported_when in form {form:?} requires non-empty id and message"
                )));
            }
            if matches!(&entry.value, ReportValue::Text(t) if t.trim().is_empty()) {
                return Err(ManifestError::MetadataMismatch(format!(
                    "reported_when {:?} records an empty value",
                    entry.id
                )));
            }
            let input = if entry.input.is_empty() {
                None
            } else {
                let owned = entry
                    .input
                    .strip_prefix(&prefix)
                    .is_some_and(|field| state_fields.contains(field));
                if !owned {
                    return Err(ManifestError::InvalidReference(format!(
                        "reported_when {:?} input {:?} is not a state fact of form {form:?}",
                        entry.id, entry.input
                    )));
                }
                Some(entry.input)
            };
            Ok(ValidatedReportedWhen {
                condition: scope.condition(entry.when)?,
                id: entry.id,
                input,
                value: entry.value,
                message: entry.message,
            })
        })
        .collect()
}
