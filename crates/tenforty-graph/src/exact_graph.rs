use crate::eval::{EvalError, EvaluationGraph};
use crate::exact::RatioText;
use crate::exact_limits::{ExactLimits, WorkMeter};
use crate::exact_number::{Exact, NumberError};
use crate::graph::{
    Bracket, BracketTable, FactSchemaError, FilingStatus, Graph, Invariant, Node, NodeId, Op,
    TableId,
};
use crate::operations::{BracketView, Tables};
use std::collections::HashMap;

pub(crate) type ExactGraphData = Graph<Exact, Option<Exact>>;

#[derive(Debug)]
pub(crate) struct ExactGraph {
    pub data: ExactGraphData,
    pub limits: ExactLimits,
    /// Named nodes, for constant-time lookups from the bindings.
    #[cfg_attr(not(any(test, feature = "python", feature = "wasm")), allow(dead_code))]
    names: HashMap<String, NodeId>,
}
type WireGraph = Graph<RatioText, Option<RatioText>>;

#[derive(Debug)]
pub(crate) struct LoadError {
    pub kind: &'static str,
    pub node: Option<NodeId>,
    pub name: Option<String>,
    pub status: Option<FilingStatus>,
    pub bracket: Option<usize>,
    pub field: Option<&'static str>,
}

impl LoadError {
    fn new(kind: &'static str) -> Self {
        Self {
            kind,
            node: None,
            name: None,
            status: None,
            bracket: None,
            field: None,
        }
    }
}

fn kind(error: NumberError) -> &'static str {
    match error {
        NumberError::Invalid => "invalid_scalar",
        NumberError::Limit => "resource_limit",
    }
}

impl ExactGraph {
    pub fn load(json: &str, limits: ExactLimits) -> Result<Self, LoadError> {
        if !limits.valid() {
            return Err(LoadError::new("invalid_limits"));
        }
        if json.len() > limits.graph_bytes {
            return Err(LoadError::new("resource_limit"));
        }
        let raw: WireGraph = serde_json::from_str(json).map_err(|error| {
            let error = error.to_string();
            let mut result = LoadError::new("invalid_json");
            if let Some((_, variant)) = error.split_once("unknown variant `") {
                result.kind = "unknown_variant";
                result.name = variant.split('`').next().map(str::to_owned);
            }
            result
        })?;
        let meter = WorkMeter::new(limits, limits.load_work);
        raw.validate_fact_schema(Some(&meter)).map_err(|error| {
            LoadError::new(match error {
                FactSchemaError::ResourceLimit => "resource_limit",
                FactSchemaError::Invalid(_) => "schema_version",
            })
        })?;
        let mut raw_nodes: Vec<_> = raw.nodes.into_iter().collect();
        raw_nodes.sort_unstable_by_key(|(id, _)| *id);
        let nodes = raw_nodes
            .into_iter()
            .map(|(id, node)| {
                let op = node.op.map_scalars(|field, value| {
                    Exact::from_ratio(&value, &meter).map_err(|error| LoadError {
                        node: Some(id),
                        field: Some(field),
                        ..LoadError::new(kind(error))
                    })
                })?;
                if let Op::TaxTableQuantize { step, .. } = &op {
                    if !step.valid_quantizer_step() {
                        return Err(LoadError {
                            node: Some(id),
                            ..LoadError::new("invalid_quantizer")
                        });
                    }
                }
                if matches!(&op, Op::PhaseOut { base, .. } if base.is_negative()) {
                    return Err(LoadError {
                        node: Some(id),
                        field: Some("base"),
                        ..LoadError::new("invalid_phase_out")
                    });
                }
                Ok((
                    id,
                    Node {
                        id: node.id,
                        name: node.name,
                        op,
                    },
                ))
            })
            .collect::<Result<HashMap<_, _>, _>>()?;
        let mut raw_tables: Vec<_> = raw.tables.into_iter().collect();
        raw_tables.sort_unstable_by(|(left, _), (right, _)| left.cmp(right));
        let tables = raw_tables
            .into_iter()
            .map(|(name, table)| {
                let brackets = table.brackets.try_map(|status, rows| {
                    let count = rows.len();
                    rows.into_iter()
                        .enumerate()
                        .map(|(bracket, row)| {
                            let context = |kind, field| LoadError {
                                name: Some(name.clone()),
                                status: Some(status),
                                bracket: Some(bracket),
                                field: Some(field),
                                ..LoadError::new(kind)
                            };
                            let scalar = |field, value| {
                                Exact::from_ratio(&value, &meter)
                                    .map_err(|error| context(kind(error), field))
                            };
                            if row.threshold.is_none() && bracket + 1 != count {
                                return Err(context("invalid_threshold", "threshold"));
                            }
                            Ok(Bracket {
                                threshold: row
                                    .threshold
                                    .map(|threshold| scalar("threshold", threshold))
                                    .transpose()?,
                                rate: scalar("rate", row.rate)?,
                            })
                        })
                        .collect::<Result<Vec<_>, LoadError>>()
                })?;
                Ok((name, BracketTable { brackets }))
            })
            .collect::<Result<HashMap<_, _>, LoadError>>()?;
        let invariants = raw
            .invariants
            .into_iter()
            .map(|invariant| {
                Ok(match invariant {
                    Invariant::Require {
                        id,
                        owner,
                        statuses,
                        when_present,
                        when_true,
                        predicates,
                        message,
                    } => Invariant::Require {
                        id,
                        owner,
                        statuses,
                        when_present,
                        when_true,
                        predicates,
                        message,
                    },
                    Invariant::Monotonic { input, output } => {
                        Invariant::Monotonic { input, output }
                    }
                    Invariant::Ordering { table, field } => Invariant::Ordering { table, field },
                    Invariant::Bounds { node, min, max } => {
                        let scalar = |field, value| {
                            Exact::from_ratio(&value, &meter).map_err(|error| LoadError {
                                name: Some(node.clone()),
                                field: Some(field),
                                ..LoadError::new(kind(error))
                            })
                        };
                        let min = scalar("min", min)?;
                        let max = scalar("max", max)?;
                        Invariant::Bounds { node, min, max }
                    }
                })
            })
            .collect::<Result<_, LoadError>>()?;

        // A node stored under another key, or two nodes with one name, has no
        // single answer to "which node is this name"; refuse it in every
        // schema, as schema 3 already does.
        let mut names = HashMap::new();
        for (&key, node) in &nodes {
            if key != node.id {
                let mut error = LoadError::new("schema_version");
                error.node = Some(key);
                return Err(error);
            }
            if let Some(name) = &node.name {
                if names.insert(name.clone(), key).is_some() {
                    let mut error = LoadError::new("schema_version");
                    error.node = Some(key);
                    error.name = Some(name.clone());
                    return Err(error);
                }
            }
        }
        Ok(Self {
            limits,
            data: Graph {
                meta: raw.meta,
                imports: raw.imports,
                nodes: nodes.into(),
                tables,
                inputs: raw.inputs,
                outputs: raw.outputs,
                invariants,
            },
            names,
        })
    }

    /// The node with this name, in constant time.
    #[cfg_attr(not(any(test, feature = "python", feature = "wasm")), allow(dead_code))]
    pub(crate) fn node_id(&self, name: &str) -> Option<NodeId> {
        self.names.get(name).copied()
    }

    #[cfg(test)]
    pub fn encode(&self) -> Result<String, serde_json::Error> {
        serde_json::to_string(&self.data)
    }
}

impl BracketView<Exact> for Bracket<Exact, Option<Exact>> {
    fn threshold(&self) -> Option<&Exact> {
        self.threshold.as_ref()
    }

    fn rate(&self) -> &Exact {
        &self.rate
    }
}

impl Tables<Exact> for ExactGraphData {
    type Bracket = Bracket<Exact, Option<Exact>>;

    fn brackets(&self, status: FilingStatus, table: &TableId) -> Option<&[Self::Bracket]> {
        self.tables
            .get(table)
            .map(|table| table.brackets.get(status).as_slice())
    }
}

impl EvaluationGraph<Exact> for ExactGraphData {
    const METERED: bool = true;
    fn validate_active(_: &Op<Exact>, _: NodeId) -> Result<(), EvalError> {
        // The bounded loader validates every exact operation before execution.
        Ok(())
    }
}
