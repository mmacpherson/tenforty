use crate::graph::{FilingStatus, NodeId};
use serde::{Deserialize, Serialize};

pub(crate) const INTEGER_LIMIT: i128 = 1 << 53;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, Serialize)]
pub enum FactUnit {
    Dollars,
    Count,
    Bool,
}

#[derive(Debug, Clone, Copy, Deserialize, Serialize)]
#[serde(tag = "absence", rename_all = "snake_case")]
pub enum Absence {
    Zero,
    Required,
    Baseline { value: bool },
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct FactPolicy {
    pub status: FilingStatus,
    #[serde(flatten)]
    pub absence: Absence,
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct FactSpec {
    pub unit: FactUnit,
    pub whole_dollars: bool,
    pub policies: Vec<FactPolicy>,
}

impl FactSpec {
    pub(crate) fn absence(&self, status: FilingStatus) -> Absence {
        self.policies
            .iter()
            .find(|policy| status == policy.status)
            .map_or(Absence::Zero, |policy| policy.absence)
    }

    pub(crate) fn discrete(&self) -> bool {
        self.unit != FactUnit::Dollars
    }

    pub(crate) fn requires_integer(&self) -> bool {
        self.discrete() || self.whole_dollars
    }

    pub(crate) fn accepts_integer(&self, value: i128) -> bool {
        match self.unit {
            FactUnit::Bool => (0..=1).contains(&value),
            FactUnit::Count => (0..INTEGER_LIMIT).contains(&value),
            FactUnit::Dollars => (-INTEGER_LIMIT + 1..INTEGER_LIMIT).contains(&value),
        }
    }
}

#[derive(Debug, Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ComparisonOp {
    Le,
    Lt,
    Eq,
}

impl ComparisonOp {
    pub(crate) fn compare(self, left: i128, right: i128) -> bool {
        match self {
            Self::Le => left <= right,
            Self::Lt => left < right,
            Self::Eq => left == right,
        }
    }
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct Comparison {
    pub op: ComparisonOp,
    pub left: IntegerExpr,
    pub right: IntegerExpr,
}

#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum IntegerExpr {
    Integer {
        #[serde(with = "integer_wire")]
        value: i64,
    },
    Node {
        node: NodeId,
    },
    Sum {
        terms: Vec<IntegerExpr>,
    },
    Subtract {
        left: Box<IntegerExpr>,
        right: Box<IntegerExpr>,
    },
}

mod integer_wire {
    use super::INTEGER_LIMIT;
    use serde::{Deserialize, Deserializer, Serializer};

    pub(super) fn serialize<S: Serializer>(value: &i64, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&value.to_string())
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<i64, D::Error> {
        use serde::de::Error;
        let text = String::deserialize(deserializer)?;
        text.parse::<i64>()
            .ok()
            .filter(|value| (-INTEGER_LIMIT + 1..INTEGER_LIMIT).contains(&i128::from(*value)))
            .filter(|value| value.to_string() == text)
            .ok_or_else(|| {
                D::Error::custom(
                    "Require integer literal must be a canonical decimal in the safe integer range",
                )
            })
    }
}
