use crate::exact::{ScalarDecode, ScalarEncode, ThresholdDecode, ThresholdEncode};
use crate::exact_limits::WorkMeter;
use crate::fact::{Absence, Comparison, FactSpec, FactUnit, IntegerExpr};
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::sync::OnceLock;
use thiserror::Error;

pub type NodeId = u32;
pub type TableId = String;

#[derive(Debug, Clone, Error)]
pub enum GraphError {
    #[error("Cycle detected: {0:?}")]
    CycleDetected(Vec<String>),
    #[error("Node {0} not found")]
    NodeNotFound(NodeId),
    #[error("Invalid TaxTableQuantize parameters at node {0}: step must be a positive finite integer, output_offset must be finite")]
    InvalidTaxTableQuantize(NodeId),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum FilingStatus {
    Single,
    MarriedJoint,
    MarriedSeparate,
    HeadOfHousehold,
    QualifyingWidow,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ByStatus<T> {
    pub single: T,
    pub married_joint: T,
    pub married_separate: T,
    pub head_of_household: T,
    pub qualifying_widow: T,
}

impl<T> ByStatus<T> {
    pub fn get(&self, status: FilingStatus) -> &T {
        match status {
            FilingStatus::Single => &self.single,
            FilingStatus::MarriedJoint => &self.married_joint,
            FilingStatus::MarriedSeparate => &self.married_separate,
            FilingStatus::HeadOfHousehold => &self.head_of_household,
            FilingStatus::QualifyingWidow => &self.qualifying_widow,
        }
    }

    pub fn uniform(value: T) -> Self
    where
        T: Clone,
    {
        ByStatus {
            single: value.clone(),
            married_joint: value.clone(),
            married_separate: value.clone(),
            head_of_household: value.clone(),
            qualifying_widow: value,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(bound(
    serialize = "S: ScalarEncode, T: ThresholdEncode",
    deserialize = "S: ScalarDecode, T: ThresholdDecode"
))]
pub struct Bracket<S = f64, T = f64> {
    /// The bracket's upper threshold; `f64::INFINITY` is the unbounded top
    /// bracket, written as a null threshold in graph JSON.
    #[serde(with = "crate::exact::threshold")]
    pub threshold: T,
    #[serde(with = "crate::exact::scalar")]
    pub rate: S,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(bound(
    serialize = "S: ScalarEncode, T: ThresholdEncode",
    deserialize = "S: ScalarDecode, T: ThresholdDecode"
))]
pub struct BracketTable<S = f64, T = f64> {
    pub brackets: ByStatus<Vec<Bracket<S, T>>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TaxTableQuantizeMode {
    Floor,
    Round,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
#[serde(bound(serialize = "S: ScalarEncode", deserialize = "S: ScalarDecode"))]
pub enum Op<S = f64> {
    Input,
    Fact {
        #[serde(flatten)]
        spec: FactSpec,
    },
    Unimplemented {
        bead: String,
        reason: String,
    },
    Present {
        fact: NodeId,
    },
    Literal {
        #[serde(with = "crate::exact::scalar")]
        value: S,
    },
    Add {
        left: NodeId,
        right: NodeId,
    },
    Sub {
        left: NodeId,
        right: NodeId,
    },
    Mul {
        left: NodeId,
        right: NodeId,
    },
    Div {
        left: NodeId,
        right: NodeId,
    },
    Max {
        left: NodeId,
        right: NodeId,
    },
    Min {
        left: NodeId,
        right: NodeId,
    },
    Floor {
        arg: NodeId,
    },
    /// Exact statutory quantization with an identity planning tangent.
    TaxTableQuantize {
        arg: NodeId,
        #[serde(with = "crate::exact::scalar")]
        step: S,
        #[serde(with = "crate::exact::scalar")]
        output_offset: S,
        mode: TaxTableQuantizeMode,
    },
    Neg {
        arg: NodeId,
    },
    BracketTax {
        table: TableId,
        income: NodeId,
    },
    PhaseOut {
        #[serde(with = "crate::exact::scalar")]
        base: S,
        #[serde(with = "crate::exact::by_status")]
        threshold: ByStatus<S>,
        #[serde(with = "crate::exact::scalar")]
        rate: S,
        agi: NodeId,
    },
    ByStatus {
        values: ByStatus<NodeId>,
    },
    IfPositive {
        cond: NodeId,
        then: NodeId,
        otherwise: NodeId,
    },
    Import {
        form: String,
        line: String,
        year: u16,
    },
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Import {
    pub form: String,
    pub line: String,
    pub year: u16,
}

impl Op<f64> {
    pub(crate) fn validate(&self, node: NodeId) -> Result<(), GraphError> {
        if let Self::TaxTableQuantize {
            step,
            output_offset,
            ..
        } = self
        {
            if !step.is_finite() || *step < 1.0 || step.fract() != 0.0 || !output_offset.is_finite()
            {
                return Err(GraphError::InvalidTaxTableQuantize(node));
            }
        }
        Ok(())
    }
}

impl<S> Op<S> {
    pub fn dependencies(&self) -> Vec<NodeId> {
        match self {
            Self::Input
            | Self::Fact { .. }
            | Self::Unimplemented { .. }
            | Self::Literal { .. }
            | Self::Import { .. } => vec![],
            Self::Present { fact } => vec![*fact],
            Self::Add { left, right }
            | Self::Sub { left, right }
            | Self::Mul { left, right }
            | Self::Div { left, right }
            | Self::Max { left, right }
            | Self::Min { left, right } => vec![*left, *right],
            Self::Floor { arg } | Self::TaxTableQuantize { arg, .. } | Self::Neg { arg } => {
                vec![*arg]
            }
            Self::BracketTax { income, .. } => vec![*income],
            Self::PhaseOut { agi, .. } => vec![*agi],
            Self::ByStatus { values } => vec![
                values.single,
                values.married_joint,
                values.married_separate,
                values.head_of_household,
                values.qualifying_widow,
            ],
            Self::IfPositive {
                cond,
                then,
                otherwise,
            } => vec![*cond, *then, *otherwise],
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(bound(serialize = "S: ScalarEncode", deserialize = "S: ScalarDecode"))]
pub struct Node<S = f64> {
    pub id: NodeId,
    pub op: Op<S>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct GraphMeta {
    /// Graph JSON schema version; the loader requires
    /// [`crate::exact::SCHEMA_VERSION`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub schema_version: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub form_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub year: Option<u16>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub generated_by: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
#[serde(bound(serialize = "S: ScalarEncode", deserialize = "S: ScalarDecode"))]
pub enum Invariant<S = f64> {
    Require {
        id: String,
        owner: String,
        statuses: Vec<FilingStatus>,
        when_present: Vec<NodeId>,
        when_true: Vec<NodeId>,
        predicates: Vec<Comparison>,
        message: String,
    },
    Monotonic {
        input: String,
        output: String,
    },
    Bounds {
        node: String,
        #[serde(with = "crate::exact::scalar")]
        min: S,
        #[serde(with = "crate::exact::scalar")]
        max: S,
    },
    Ordering {
        table: TableId,
        field: String,
    },
}

/// A graph's nodes by id, with an index from name to node.
///
/// Reads go through `Deref` to the map. Every way to change a node goes
/// through a method here that drops the index, so the index, rebuilt on the
/// next lookup, always describes the current nodes.
#[derive(Clone)]
pub struct Nodes<S = f64> {
    by_id: HashMap<NodeId, Node<S>>,
    by_name: OnceLock<HashMap<String, NameSlot>>,
}

#[derive(Clone, Copy)]
enum NameSlot {
    Unique(NodeId),
    /// Several nodes carry this name. The answer is whichever the scan meets
    /// first, so lookup runs the scan rather than pick one here.
    Shared,
}

impl<S> Nodes<S> {
    fn names(&self) -> &HashMap<String, NameSlot> {
        self.by_name.get_or_init(|| {
            let mut names = HashMap::with_capacity(self.by_id.len());
            for (&key, node) in &self.by_id {
                if let Some(name) = &node.name {
                    names
                        .entry(name.clone())
                        .and_modify(|slot| *slot = NameSlot::Shared)
                        .or_insert(NameSlot::Unique(key));
                }
            }
            names
        })
    }

    /// The node named `name`: the node a scan over every node would return.
    pub fn by_name(&self, name: &str) -> Option<&Node<S>> {
        match self.names().get(name)? {
            NameSlot::Unique(key) => self.by_id.get(key),
            NameSlot::Shared => self
                .by_id
                .values()
                .find(|node| node.name.as_deref() == Some(name)),
        }
    }

    fn changed(&mut self) -> &mut HashMap<NodeId, Node<S>> {
        self.by_name.take();
        &mut self.by_id
    }

    pub fn insert(&mut self, id: NodeId, node: Node<S>) -> Option<Node<S>> {
        self.changed().insert(id, node)
    }

    pub fn get_mut(&mut self, id: &NodeId) -> Option<&mut Node<S>> {
        self.changed().get_mut(id)
    }

    pub fn remove(&mut self, id: &NodeId) -> Option<Node<S>> {
        self.changed().remove(id)
    }

    pub fn into_inner(self) -> HashMap<NodeId, Node<S>> {
        self.by_id
    }
}

impl<S> std::ops::Deref for Nodes<S> {
    type Target = HashMap<NodeId, Node<S>>;

    fn deref(&self) -> &Self::Target {
        &self.by_id
    }
}

impl<S> Default for Nodes<S> {
    fn default() -> Self {
        HashMap::new().into()
    }
}

impl<S> From<HashMap<NodeId, Node<S>>> for Nodes<S> {
    fn from(by_id: HashMap<NodeId, Node<S>>) -> Self {
        Self {
            by_id,
            by_name: OnceLock::new(),
        }
    }
}

impl<S> FromIterator<(NodeId, Node<S>)> for Nodes<S> {
    fn from_iter<I: IntoIterator<Item = (NodeId, Node<S>)>>(iter: I) -> Self {
        HashMap::from_iter(iter).into()
    }
}

impl<S> IntoIterator for Nodes<S> {
    type Item = (NodeId, Node<S>);
    type IntoIter = std::collections::hash_map::IntoIter<NodeId, Node<S>>;

    fn into_iter(self) -> Self::IntoIter {
        self.by_id.into_iter()
    }
}

impl<'a, S> IntoIterator for &'a Nodes<S> {
    type Item = (&'a NodeId, &'a Node<S>);
    type IntoIter = std::collections::hash_map::Iter<'a, NodeId, Node<S>>;

    fn into_iter(self) -> Self::IntoIter {
        self.by_id.iter()
    }
}

impl<S: std::fmt::Debug> std::fmt::Debug for Nodes<S> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.by_id.fmt(f)
    }
}

impl<S> Serialize for Nodes<S>
where
    Node<S>: Serialize,
{
    fn serialize<Z: serde::Serializer>(&self, serializer: Z) -> Result<Z::Ok, Z::Error> {
        self.by_id.serialize(serializer)
    }
}

impl<'de, S> Deserialize<'de> for Nodes<S>
where
    Node<S>: Deserialize<'de>,
{
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        HashMap::deserialize(deserializer).map(Self::from)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(bound(
    serialize = "S: ScalarEncode, T: ThresholdEncode",
    deserialize = "S: ScalarDecode, T: ThresholdDecode"
))]
pub struct Graph<S = f64, T = f64> {
    #[serde(default)]
    pub meta: Option<GraphMeta>,
    #[serde(default)]
    pub imports: Vec<Import>,
    pub nodes: Nodes<S>,
    #[serde(default)]
    pub tables: HashMap<TableId, BracketTable<S, T>>,
    #[serde(default)]
    pub inputs: Vec<NodeId>,
    pub outputs: Vec<NodeId>,
    #[serde(default)]
    pub invariants: Vec<Invariant<S>>,
}

#[derive(Debug, Error)]
pub(crate) enum FactSchemaError {
    #[error("{0}")]
    Invalid(String),
    #[error("graph schema validation exceeded its work limit")]
    ResourceLimit,
}

impl From<String> for FactSchemaError {
    fn from(message: String) -> Self {
        Self::Invalid(message)
    }
}

impl<S, T> Graph<S, T> {
    pub(crate) fn has_fact_schema(&self) -> bool {
        self.meta.as_ref().and_then(|meta| meta.schema_version) == Some(3)
    }

    pub(crate) fn validate_fact_schema(
        &self,
        meter: Option<&WorkMeter>,
    ) -> Result<(), FactSchemaError> {
        let charge = |size: usize| {
            if meter.is_some_and(|meter| meter.charge(size as u64).is_none()) {
                Err(FactSchemaError::ResourceLimit)
            } else {
                Ok(())
            }
        };
        let version = self.meta.as_ref().and_then(|meta| meta.schema_version);
        if version == Some(2)
            && !self
                .invariants
                .iter()
                .any(|rule| matches!(rule, Invariant::Require { .. }))
            && !self.nodes.values().any(|node| {
                matches!(
                    node.op,
                    Op::Fact { .. } | Op::Present { .. } | Op::Unimplemented { .. }
                )
            })
        {
            return Ok(());
        }
        if !self.has_fact_schema() {
            return Err(
                format!("unsupported graph schema version or operation for {version:?}").into(),
            );
        }
        charge(self.inputs.len())?;
        charge(self.nodes.len())?;
        let inputs: HashSet<_> = self.inputs.iter().copied().collect();
        let valid_source =
            |node: &Node<S>| matches!(node.op, Op::Input | Op::Fact { .. } | Op::Import { .. });
        if inputs.len() != self.inputs.len()
            || inputs
                .iter()
                .any(|id| !self.nodes.get(id).is_some_and(valid_source))
        {
            return Err("invalid writable input inventory".to_owned().into());
        }
        let mut names = HashSet::new();
        for (&id, node) in &self.nodes {
            if id != node.id || node.name.as_ref().is_some_and(|name| !names.insert(name)) {
                return Err(format!("invalid id or duplicate name at node {id}").into());
            }
            match &node.op {
                Op::Fact { spec } => {
                    charge(spec.policies.len())?;
                    let statuses: HashSet<_> =
                        spec.policies.iter().map(|rule| rule.status).collect();
                    if !inputs.contains(&id)
                        || statuses.is_empty()
                        || statuses.len() != spec.policies.len()
                        || spec.whole_dollars && spec.unit != FactUnit::Dollars
                        || spec.unit != FactUnit::Bool
                            && spec
                                .policies
                                .iter()
                                .any(|rule| matches!(rule.absence, Absence::Baseline { .. }))
                    {
                        return Err(format!("invalid fact at node {id}").into());
                    }
                }
                Op::Present { fact }
                    if !self
                        .nodes
                        .get(fact)
                        .is_some_and(|node| matches!(node.op, Op::Fact { .. })) =>
                {
                    return Err(format!("invalid presence reference at node {id}").into());
                }
                Op::Unimplemented { bead, reason }
                    if bead.trim().is_empty() || reason.trim().is_empty() =>
                {
                    return Err(
                        format!("unimplemented node {id} must name its reason and issue").into(),
                    );
                }
                _ => {}
            }
        }
        let mut identifiers = HashSet::new();
        for rule in &self.invariants {
            charge(1)?;
            if let Invariant::Require {
                id,
                owner,
                statuses,
                when_present,
                when_true,
                predicates,
                message,
            } = rule
            {
                charge(statuses.len())?;
                charge(when_present.len())?;
                charge(when_true.len())?;
                charge(predicates.len())?;
                let unique_statuses = statuses.iter().copied().collect::<HashSet<_>>();
                if id.trim().is_empty()
                    || !identifiers.insert(id)
                    || owner.trim().is_empty()
                    || message.trim().is_empty()
                    || statuses.is_empty()
                    || unique_statuses.len() != statuses.len()
                    || predicates.is_empty()
                    || when_present.iter().any(|id| {
                        !self
                            .nodes
                            .get(id)
                            .is_some_and(|node| matches!(node.op, Op::Fact { .. }))
                    })
                    || when_true.iter().any(|id| {
                        !self.nodes.get(id).is_some_and(
                        |node| matches!(&node.op, Op::Fact { spec } if spec.unit == FactUnit::Bool),
                    )
                    })
                {
                    return Err(format!("invalid require invariant '{id}'").into());
                }
                let mut quantities: Vec<_> = predicates
                    .iter()
                    .flat_map(|predicate| [&predicate.left, &predicate.right])
                    .collect();
                while let Some(quantity) = quantities.pop() {
                    charge(1)?;
                    match quantity {
                        IntegerExpr::Node { node } if !self.nodes.contains_key(node) => {
                            return Err(format!("unknown node {node} in invariant '{id}'").into())
                        }
                        IntegerExpr::Sum { terms } => {
                            charge(terms.len())?;
                            quantities.extend(terms);
                        }
                        IntegerExpr::Subtract { left, right } => {
                            quantities.extend([left.as_ref(), right.as_ref()])
                        }
                        _ => {}
                    }
                }
            }
        }
        Ok(())
    }
}

impl Graph {
    pub fn from_json(json: &str) -> Result<Self, serde_json::Error> {
        use serde::de::Error as _;
        let graph: Self = serde_json::from_str(json)?;
        graph
            .validate_fact_schema(None)
            .map_err(serde_json::Error::custom)?;
        for (table_id, table) in &graph.tables {
            for brackets in [
                &table.brackets.single,
                &table.brackets.married_joint,
                &table.brackets.married_separate,
                &table.brackets.head_of_household,
                &table.brackets.qualifying_widow,
            ] {
                let interior = &brackets[..brackets.len().saturating_sub(1)];
                if interior.iter().any(|b| b.threshold == f64::INFINITY) {
                    return Err(serde_json::Error::custom(format!(
                        "table {table_id}: only the last bracket may be unbounded"
                    )));
                }
            }
        }
        for (id, node) in &graph.nodes {
            node.op
                .validate(*id)
                .map_err(<serde_json::Error as serde::de::Error>::custom)?;
        }
        graph.nodes.names();
        Ok(graph)
    }

    /// Serialize using the graph's declared schema version.
    ///
    /// Each value is written as the exact value of the f64 the graph holds, not
    /// the spec's source literal: `11/250` saves as
    /// `3170534137668829/72057594037927936`. Until tenforty-yxun.4 keeps exact
    /// values in memory, use the spec compiler, not this, to produce graphs.
    pub fn to_json(&self) -> Result<String, serde_json::Error> {
        let mut graph = self.clone();
        graph
            .meta
            .get_or_insert_with(GraphMeta::default)
            .schema_version
            .get_or_insert(crate::exact::SCHEMA_VERSION);
        serde_json::to_string_pretty(&graph)
    }
}

impl<S, T> Graph<S, T> {
    pub fn node_by_name(&self, name: &str) -> Option<&Node<S>> {
        self.nodes.by_name(name)
    }

    pub fn node_id_by_name(&self, name: &str) -> Option<NodeId> {
        self.node_by_name(name).map(|n| n.id)
    }

    pub fn output_node_by_name(&self, name: &str) -> Option<&Node<S>> {
        self.outputs
            .iter()
            .filter_map(|id| self.nodes.get(id))
            .find(|n| n.name.as_deref() == Some(name))
    }

    pub fn output_node_id_by_name(&self, name: &str) -> Option<NodeId> {
        self.output_node_by_name(name).map(|n| n.id)
    }
}

impl Graph {
    pub fn topological_order(&self) -> Result<Vec<NodeId>, GraphError> {
        let mut result = Vec::with_capacity(self.nodes.len());
        let mut visited = std::collections::HashSet::new();
        let mut temp_mark = std::collections::HashSet::new();
        let mut stack = Vec::new();

        fn visit(
            id: NodeId,
            graph: &Graph,
            visited: &mut std::collections::HashSet<NodeId>,
            temp_mark: &mut std::collections::HashSet<NodeId>,
            stack: &mut Vec<NodeId>,
            result: &mut Vec<NodeId>,
        ) -> Result<(), GraphError> {
            if visited.contains(&id) {
                return Ok(());
            }
            if temp_mark.contains(&id) {
                let start = stack.iter().position(|&node_id| node_id == id).unwrap_or(0);
                let mut cycle_ids: Vec<NodeId> = stack[start..].to_vec();
                cycle_ids.push(id);
                let cycle = cycle_ids
                    .into_iter()
                    .map(|id| {
                        graph
                            .nodes
                            .get(&id)
                            .and_then(|n| n.name.clone())
                            .unwrap_or_else(|| format!("node_{id}"))
                    })
                    .collect();
                return Err(GraphError::CycleDetected(cycle));
            }
            temp_mark.insert(id);
            stack.push(id);

            if let Some(node) = graph.nodes.get(&id) {
                node.op.validate(id)?;
                for dep in node.op.dependencies() {
                    visit(dep, graph, visited, temp_mark, stack, result)?;
                }
            }

            stack.pop();
            temp_mark.remove(&id);
            visited.insert(id);
            result.push(id);
            Ok(())
        }

        for &id in self.nodes.keys() {
            visit(
                id,
                self,
                &mut visited,
                &mut temp_mark,
                &mut stack,
                &mut result,
            )?;
        }

        Ok(result)
    }

    /// Topological order of just the nodes reachable from `roots`.
    ///
    /// Unlike [`topological_order`](Self::topological_order), this seeds the
    /// DFS from `roots` (typically the requested outputs) rather than every
    /// node, so the result contains only what those outputs actually depend on.
    /// `ByStatus` follows only the branch selected by `filing_status`, matching
    /// how the interpreter evaluates it — the other branches are neither
    /// evaluated nor emitted. The result is a valid topological order (each node
    /// appears after its dependencies), so a lowerer can consume it directly.
    pub fn reachable_topological_order(
        &self,
        roots: &[NodeId],
        filing_status: FilingStatus,
    ) -> Result<Vec<NodeId>, GraphError> {
        let mut result = Vec::new();
        let mut visited = std::collections::HashSet::new();
        let mut temp_mark = std::collections::HashSet::new();
        let mut stack = Vec::new();

        fn visit(
            id: NodeId,
            graph: &Graph,
            filing_status: FilingStatus,
            visited: &mut std::collections::HashSet<NodeId>,
            temp_mark: &mut std::collections::HashSet<NodeId>,
            stack: &mut Vec<NodeId>,
            result: &mut Vec<NodeId>,
        ) -> Result<(), GraphError> {
            if visited.contains(&id) {
                return Ok(());
            }
            if temp_mark.contains(&id) {
                let start = stack.iter().position(|&node_id| node_id == id).unwrap_or(0);
                let mut cycle_ids: Vec<NodeId> = stack[start..].to_vec();
                cycle_ids.push(id);
                let cycle = cycle_ids
                    .into_iter()
                    .map(|id| {
                        graph
                            .nodes
                            .get(&id)
                            .and_then(|n| n.name.clone())
                            .unwrap_or_else(|| format!("node_{id}"))
                    })
                    .collect();
                return Err(GraphError::CycleDetected(cycle));
            }
            temp_mark.insert(id);
            stack.push(id);

            if let Some(node) = graph.nodes.get(&id) {
                node.op.validate(id)?;
                let deps = match &node.op {
                    Op::ByStatus { values } => vec![*values.get(filing_status)],
                    other => other.dependencies(),
                };
                for dep in deps {
                    visit(dep, graph, filing_status, visited, temp_mark, stack, result)?;
                }
            }

            stack.pop();
            temp_mark.remove(&id);
            visited.insert(id);
            result.push(id);
            Ok(())
        }

        for &root in roots {
            visit(
                root,
                self,
                filing_status,
                &mut visited,
                &mut temp_mark,
                &mut stack,
                &mut result,
            )?;
        }

        Ok(result)
    }
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
impl<T> ByStatus<T> {
    pub(crate) fn try_map<U, E>(
        self,
        mut map: impl FnMut(FilingStatus, T) -> Result<U, E>,
    ) -> Result<ByStatus<U>, E> {
        Ok(ByStatus {
            single: map(FilingStatus::Single, self.single)?,
            married_joint: map(FilingStatus::MarriedJoint, self.married_joint)?,
            married_separate: map(FilingStatus::MarriedSeparate, self.married_separate)?,
            head_of_household: map(FilingStatus::HeadOfHousehold, self.head_of_household)?,
            qualifying_widow: map(FilingStatus::QualifyingWidow, self.qualifying_widow)?,
        })
    }
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
impl<S> Op<S> {
    pub(crate) fn map_scalars<U, E>(
        self,
        mut map: impl FnMut(&'static str, S) -> Result<U, E>,
    ) -> Result<Op<U>, E> {
        use Op::*;
        Ok(match self {
            Input => Input,
            Fact { spec } => Fact { spec },
            Unimplemented { bead, reason } => Unimplemented { bead, reason },
            Present { fact } => Present { fact },
            Import { form, line, year } => Import { form, line, year },
            Literal { value } => Literal {
                value: map("value", value)?,
            },
            Add { left, right } => Add { left, right },
            Sub { left, right } => Sub { left, right },
            Mul { left, right } => Mul { left, right },
            Div { left, right } => Div { left, right },
            Max { left, right } => Max { left, right },
            Min { left, right } => Min { left, right },
            Floor { arg } => Floor { arg },
            Neg { arg } => Neg { arg },
            TaxTableQuantize {
                arg,
                step,
                output_offset,
                mode,
            } => TaxTableQuantize {
                arg,
                step: map("step", step)?,
                output_offset: map("output_offset", output_offset)?,
                mode,
            },
            BracketTax { table, income } => BracketTax { table, income },
            PhaseOut {
                base,
                threshold,
                rate,
                agi,
            } => PhaseOut {
                base: map("base", base)?,
                threshold: threshold.try_map(|_, value| map("threshold", value))?,
                rate: map("rate", rate)?,
                agi,
            },
            ByStatus { values } => ByStatus { values },
            IfPositive {
                cond,
                then,
                otherwise,
            } => IfPositive {
                cond,
                then,
                otherwise,
            },
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_by_status_get() {
        let values = ByStatus {
            single: 12950.0,
            married_joint: 25900.0,
            married_separate: 12950.0,
            head_of_household: 19400.0,
            qualifying_widow: 25900.0,
        };

        assert_eq!(*values.get(FilingStatus::Single), 12950.0);
        assert_eq!(*values.get(FilingStatus::MarriedJoint), 25900.0);
    }

    #[test]
    fn test_graph_json_roundtrip() {
        let json = r#"{
            "meta": {"schema_version": 2},
            "nodes": {
                "0": {"id": 0, "op": {"type": "input"}, "name": "income"},
                "1": {"id": 1, "op": {"type": "literal", "value": {"n": "12950", "d": "1"}}, "name": "std_ded"},
                "2": {"id": 2, "op": {"type": "sub", "left": 0, "right": 1}, "name": "taxable"}
            },
            "tables": {},
            "inputs": [0],
            "outputs": [2]
        }"#;

        let graph = Graph::from_json(json).unwrap();
        assert_eq!(graph.nodes.len(), 3);
        assert_eq!(graph.inputs, vec![0]);
        assert_eq!(graph.outputs, vec![2]);
    }

    #[test]
    fn test_topological_order_cycle() {
        let mut nodes = HashMap::new();
        // Node 0 depends on node 1, node 1 depends on node 0
        nodes.insert(
            0,
            Node {
                id: 0,
                op: Op::Add { left: 1, right: 0 },
                name: Some("node_a".to_string()),
            },
        );
        nodes.insert(
            1,
            Node {
                id: 1,
                op: Op::Neg { arg: 0 },
                name: Some("node_b".to_string()),
            },
        );

        let graph = Graph {
            meta: None,
            nodes: nodes.into(),
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![],
            outputs: vec![0],
            invariants: vec![],
        };

        let result = graph.topological_order();
        assert!(result.is_err());
        if let Err(GraphError::CycleDetected(cycle)) = result {
            assert!(cycle.contains(&"node_a".to_string()));
            assert!(cycle.contains(&"node_b".to_string()));
        } else {
            panic!("Expected CycleDetected error, got {:?}", result);
        }
    }
}
