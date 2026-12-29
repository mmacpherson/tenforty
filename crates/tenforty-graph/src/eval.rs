use crate::exact_limits::{OperationSite, WorkMeter};
use crate::fact::{Absence, ComparisonOp, FactSpec, IntegerExpr};
use crate::graph::{FilingStatus, Graph, GraphError, Invariant, NodeId, Op};
use crate::operation_math::Scalar;
use crate::operations::{self, Context, Tables, ValueResolver};
#[cfg(feature = "parallel")]
use rayon::prelude::*;
use std::collections::{HashMap, HashSet};
use std::hash::{BuildHasher, BuildHasherDefault, Hasher};
use std::sync::Arc;
use thiserror::Error;

#[derive(Debug, Clone, Error)]
pub enum EvalError {
    #[error("Input '{0}' not set")]
    InputNotSet(String),
    #[error("Input '{name}' must be a finite number, got {value}")]
    NonFiniteInput { name: String, value: f64 },
    #[error("Required fact '{0}' not supplied")]
    RequiredFact(String),
    #[error("'{0}' is not a writable input")]
    NonWritableNode(String),
    #[error("Cannot write unimplemented node '{name}': {bead}")]
    StubWrite { name: String, bead: String },
    #[error("Fact '{name}' must satisfy its {domain:?} domain")]
    FactValueDomain {
        name: String,
        domain: crate::fact::FactUnit,
    },
    #[error("'{0}' is a discrete input and cannot be a continuous axis")]
    DiscreteAxis(String),
    #[error("Unknown require invariant '{0}'")]
    UnknownInvariant(String),
    #[error("Invariant '{id}': {message}")]
    InvariantFailed {
        id: String,
        message: String,
        left: i128,
        right: i128,
        op: ComparisonOp,
    },
    #[error("Invariant '{id}' encountered a value outside its integer domain at {node:?}")]
    InvariantIntegerDomain { id: String, node: Option<NodeId> },
    #[error("Invariant '{0}' exceeded its work limit")]
    InvariantResourceLimit(String),
    #[error("Node {0} not found")]
    NodeNotFound(NodeId),
    #[error("Node '{0}' not found")]
    NodeNameNotFound(String),
    #[error("Table '{0}' not found")]
    TableNotFound(String),
    #[error("Division by zero at node {0}")]
    DivisionByZero(NodeId),
    #[error("Op work limit exceeded at node {0}")]
    ResourceLimit(NodeId),
    #[error("Cycle detected: {0:?}")]
    CycleDetected(Vec<String>),
    #[error(transparent)]
    Graph(#[from] GraphError),
}

pub(crate) fn ensure_finite(name: &str, value: f64) -> Result<(), EvalError> {
    if value.is_finite() {
        Ok(())
    } else {
        Err(EvalError::NonFiniteInput {
            name: name.to_string(),
            value,
        })
    }
}

/// Hashes a `NodeId` key with one multiply (the FxHash step). Node ids are
/// small integers fixed by the graph, whose author already controls the whole
/// computation, so SipHash's resistance to chosen-key collisions guards nothing.
#[derive(Default, Clone, Copy)]
pub(crate) struct NodeHasher(u64);

impl Hasher for NodeHasher {
    fn finish(&self) -> u64 {
        self.0
    }

    fn write(&mut self, bytes: &[u8]) {
        for &byte in bytes {
            self.add(u64::from(byte));
        }
    }

    fn write_u32(&mut self, value: u32) {
        self.add(u64::from(value));
    }

    fn write_u64(&mut self, value: u64) {
        self.add(value);
    }

    fn write_usize(&mut self, value: usize) {
        self.add(value as u64);
    }

    fn write_isize(&mut self, value: isize) {
        self.add(value as u64);
    }
}

impl NodeHasher {
    fn add(&mut self, word: u64) {
        self.0 = (self.0.rotate_left(5) ^ word).wrapping_mul(0x51_7c_c1_b7_27_22_0a_95);
    }
}

pub(crate) type NodeHashBuilder = BuildHasherDefault<NodeHasher>;
pub(crate) type NodeMap<V> = HashMap<NodeId, V, NodeHashBuilder>;
pub(crate) type NodeSet = HashSet<NodeId, NodeHashBuilder>;

pub struct Runtime<'g, S = f64, T = f64, M = ()> {
    graph: &'g Graph<S, T>,
    filing_status: FilingStatus,
    inputs: NodeMap<S>,
    cache: NodeMap<S>,
    meter: M,
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub(crate) requests: Option<Vec<NodeId>>,
    visiting: NodeSet,
    stack: Vec<NodeId>,
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
enum PointContinuation<'g, S, B> {
    Forward,
    Select(operations::IfPositive),
    Unary,
    Left(NodeId),
    Right(NodeId, S),
    Bracket(&'g [B]),
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
struct ReadyOperands<S>(std::array::IntoIter<Option<(NodeId, S)>, 2>);

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
impl<S> ValueResolver<S> for ReadyOperands<S> {
    fn value(&mut self, id: NodeId) -> Result<S, EvalError> {
        let (expected, value) = self.0.next().flatten().expect("missing ready operand");
        assert_eq!(id, expected, "point plan did not match operation demand");
        Ok(value)
    }

    fn input(&mut self, _: NodeId) -> Result<S, EvalError> {
        unreachable!("a strict point operation does not directly read input")
    }

    fn present(&self, _: NodeId) -> bool {
        unreachable!("a strict point operation does not inspect presence")
    }
}

impl<'g> Runtime<'g> {
    pub fn new(graph: &'g Graph, filing_status: FilingStatus) -> Self {
        Self::with_inputs(graph, filing_status, HashMap::new(), ())
    }

    pub fn set(&mut self, name: &str, value: f64) -> Result<(), EvalError> {
        let node_id = self
            .graph
            .node_id_by_name(name)
            .ok_or_else(|| EvalError::InputNotSet(name.to_string()))?;
        if !self.graph.has_fact_schema() {
            ensure_finite(name, value)?;
        }
        self.set_by_id(node_id, value)
    }

    pub fn set_by_id(&mut self, node_id: NodeId, value: f64) -> Result<(), EvalError> {
        if self.graph.has_fact_schema() {
            self.graph.validate_set(node_id, &value)?;
            if !value.is_finite() {
                ensure_finite(&self.graph.node_label(node_id), value)?;
            }
        }
        self.inputs.insert(node_id, value);
        self.cache.clear();
        Ok(())
    }

    pub fn unset(&mut self, name: &str) -> Result<(), EvalError> {
        let id = self
            .graph
            .node_id_by_name(name)
            .ok_or_else(|| EvalError::InputNotSet(name.to_owned()))?;
        self.unset_by_id(id)
    }

    pub fn unset_by_id(&mut self, id: NodeId) -> Result<(), EvalError> {
        self.graph.writable_fact(id)?;
        self.inputs.remove(&id);
        self.cache.clear();
        Ok(())
    }

    pub fn set_filing_status(&mut self, status: FilingStatus) {
        self.filing_status = status;
        self.cache.clear();
    }

    pub fn check_invariants(&mut self, ids: &[&str]) -> Result<(), EvalError> {
        self.check_require(ids)
    }

    pub(crate) fn restore_input(&mut self, id: NodeId, value: Option<f64>) {
        if let Some(value) = value {
            self.inputs.insert(id, value);
        } else {
            self.inputs.remove(&id);
        }
        self.cache.clear();
    }

    pub fn eval(&mut self, name: &str) -> Result<f64, EvalError> {
        let node_id = self
            .graph
            .node_id_by_name(name)
            .ok_or_else(|| EvalError::NodeNameNotFound(name.to_string()))?;
        self.visiting.clear();
        self.stack.clear();
        self.eval_node(node_id)
    }

    pub fn eval_node(&mut self, node_id: NodeId) -> Result<f64, EvalError> {
        let result = self.resolve(node_id);
        if result.is_err() && self.graph.has_fact_schema() {
            self.cache.clear();
        }
        result
    }

    pub(crate) fn get_all_values(&self) -> &NodeMap<f64> {
        &self.cache
    }

    #[cfg(feature = "python")]
    pub(crate) fn trace_inputs(&self) -> &NodeMap<f64> {
        &self.inputs
    }

    pub fn input_value(&self, node_id: NodeId) -> Option<f64> {
        self.inputs.get(&node_id).copied()
    }

    pub fn filing_status(&self) -> FilingStatus {
        self.filing_status
    }

    pub fn graph(&self) -> &'g Graph {
        self.graph
    }
}

pub(crate) trait EvaluationMeter<'g>: Copy {
    fn meter(self) -> Option<&'g WorkMeter>;
}

impl<'g> EvaluationMeter<'g> for () {
    fn meter(self) -> Option<&'g WorkMeter> {
        None
    }
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
impl<'g> EvaluationMeter<'g> for &'g WorkMeter {
    fn meter(self) -> Option<&'g WorkMeter> {
        Some(self)
    }
}

pub(crate) trait EvaluationGraph<S>: Tables<S> {
    const METERED: bool;
    fn validate_active(op: &Op<S>, node: NodeId) -> Result<(), EvalError>;
}

impl EvaluationGraph<f64> for Graph {
    const METERED: bool = false;
    fn validate_active(op: &Op<f64>, node: NodeId) -> Result<(), EvalError> {
        op.validate(node).map_err(Into::into)
    }
}

impl<'g, S, T, M> Runtime<'g, S, T, M> {
    pub(crate) fn with_inputs(
        graph: &'g Graph<S, T>,
        filing_status: FilingStatus,
        inputs: impl IntoIterator<Item = (NodeId, S)>,
        meter: M,
    ) -> Self {
        Self {
            graph,
            filing_status,
            inputs: inputs.into_iter().collect(),
            cache: NodeMap::default(),
            meter,
            #[cfg(any(
                test,
                feature = "python",
                feature = "wasm",
                all(target_arch = "wasm32", feature = "exact-runtime-qa")
            ))]
            requests: None,
            visiting: NodeSet::default(),
            stack: Vec::new(),
        }
    }

    /// Start from values a previous traversal over the same inputs resolved.
    #[cfg(any(feature = "python", feature = "wasm"))]
    pub(crate) fn seed_cache(&mut self, cache: NodeMap<S>) {
        self.cache = cache;
    }

    #[cfg(any(feature = "python", feature = "wasm"))]
    pub(crate) fn take_cache(&mut self) -> NodeMap<S> {
        std::mem::take(&mut self.cache)
    }

    #[cfg(any(
        test,
        feature = "python",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub(crate) fn point_cache(&self) -> &NodeMap<S> {
        &self.cache
    }

    pub(crate) fn resolve(&mut self, node_id: NodeId) -> Result<S, EvalError>
    where
        S: Scalar,
        M: EvaluationMeter<'g>,
        Graph<S, T>: EvaluationGraph<S>,
    {
        #[cfg(any(
            test,
            feature = "python",
            feature = "wasm",
            all(target_arch = "wasm32", feature = "exact-runtime-qa")
        ))]
        if Graph::<S, T>::METERED {
            return self.resolve_iterative(node_id);
        }
        #[cfg(any(
            test,
            feature = "python",
            feature = "wasm",
            all(target_arch = "wasm32", feature = "exact-runtime-qa")
        ))]
        if let Some(requests) = &mut self.requests {
            requests.push(node_id);
        }
        let meter = self.meter.meter();
        let site = if Graph::<S, T>::METERED {
            let site = OperationSite {
                node: node_id,
                meter,
            };
            meter
                .and_then(|meter| meter.charge(1))
                .ok_or_else(|| site.limit())?;
            site
        } else {
            OperationSite::unmetered(node_id)
        };
        if let Some(cached) = self.cache.get(&node_id) {
            return Ok(cached.clone());
        }

        if self.visiting.contains(&node_id) {
            let start = self.stack.iter().position(|&id| id == node_id).unwrap_or(0);
            let mut cycle_ids: Vec<NodeId> = self.stack[start..].to_vec();
            cycle_ids.push(node_id);
            let cycle = cycle_ids
                .into_iter()
                .map(|id| {
                    self.graph
                        .nodes
                        .get(&id)
                        .and_then(|n| n.name.clone())
                        .unwrap_or_else(|| format!("node_{id}"))
                })
                .collect();
            return Err(EvalError::CycleDetected(cycle));
        }

        if Graph::<S, T>::METERED
            && meter.is_some_and(|meter| self.stack.len() >= meter.limits.depth)
        {
            return Err(site.limit());
        }
        self.visiting.insert(node_id);
        self.stack.push(node_id);

        let node = self
            .graph
            .nodes
            .get(&node_id)
            .ok_or(EvalError::NodeNotFound(node_id))?;

        let result = Graph::<S, T>::validate_active(&node.op, node_id).and_then(|()| {
            operations::value_typed(
                &node.op,
                site,
                Context {
                    graph: self.graph,
                    status: self.filing_status,
                },
                self,
            )
        });
        self.stack.pop();
        self.visiting.remove(&node_id);

        let value = result?;
        self.cache.insert(node_id, value.clone());
        Ok(value)
    }

    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn resolve_iterative(&mut self, root: NodeId) -> Result<S, EvalError>
    where
        S: Scalar,
        M: EvaluationMeter<'g>,
        Graph<S, T>: EvaluationGraph<S>,
    {
        use operations::PointStart;

        let graph = self.graph;
        let status = self.filing_status;
        let context = || Context { graph, status };
        let meter = self.meter.meter();
        let mut frames = Vec::new();
        let mut visiting = NodeSet::default();
        let mut requested = root;

        'request: loop {
            if let Some(requests) = &mut self.requests {
                requests.push(requested);
            }
            let site = OperationSite {
                node: requested,
                meter,
            };
            let metered = meter
                .filter(|meter| meter.charge(1).is_some())
                .ok_or_else(|| site.limit())?;
            let mut value = if let Some(cached) = self.cache.get(&requested) {
                cached.clone()
            } else {
                if visiting.contains(&requested) {
                    let cycle = frames
                        .iter()
                        .map(|&(id, _)| id)
                        .skip_while(|&id| id != requested)
                        .chain(std::iter::once(requested))
                        .map(|id| {
                            graph
                                .nodes
                                .get(&id)
                                .and_then(|node| node.name.clone())
                                .unwrap_or_else(|| format!("node_{id}"))
                        })
                        .collect();
                    return Err(EvalError::CycleDetected(cycle));
                }
                if frames.len() >= metered.limits.depth {
                    return Err(site.limit());
                }
                let node = graph
                    .nodes
                    .get(&requested)
                    .ok_or(EvalError::NodeNotFound(requested))?;
                Graph::<S, T>::validate_active(&node.op, requested)?;
                let demand = match operations::point_start(&node.op, context())? {
                    PointStart::Input => Ok(self.input(requested)?),
                    PointStart::Present(fact) => Ok(operations::presence_value(self.present(fact))),
                    PointStart::Immediate(value) => Ok(value),
                    PointStart::Unary(arg) => Err((arg, PointContinuation::Unary)),
                    PointStart::Binary(left, right) => Err((left, PointContinuation::Left(right))),
                    PointStart::Forward(child) => Err((child, PointContinuation::Forward)),
                    PointStart::Select(selector) => {
                        Err((selector.condition, PointContinuation::Select(selector)))
                    }
                    PointStart::BracketIncome(child, rows) => {
                        Err((child, PointContinuation::Bracket(rows)))
                    }
                };
                match demand {
                    Ok(value) => {
                        self.cache.insert(requested, value.clone());
                        value
                    }
                    Err((child, continuation)) => {
                        visiting.insert(requested);
                        frames.push((requested, continuation));
                        requested = child;
                        continue 'request;
                    }
                }
            };

            let mut completed = requested;
            while let Some((parent, continuation)) = frames.pop() {
                let site = OperationSite {
                    node: parent,
                    meter,
                };
                let finish = |ready: [Option<(NodeId, S)>; 2]| {
                    operations::value_typed(
                        &graph.nodes[&parent].op,
                        site,
                        context(),
                        &mut ReadyOperands(ready.into_iter()),
                    )
                };
                value = match continuation {
                    PointContinuation::Select(selector) => {
                        requested = selector.selected(&value, site)?;
                        frames.push((parent, PointContinuation::Forward));
                        continue 'request;
                    }
                    PointContinuation::Left(right) => {
                        frames.push((parent, PointContinuation::Right(completed, value)));
                        requested = right;
                        continue 'request;
                    }
                    PointContinuation::Unary => finish([Some((completed, value)), None])?,
                    PointContinuation::Right(left, first) => {
                        finish([Some((left, first)), Some((completed, value))])?
                    }
                    PointContinuation::Bracket(rows) => {
                        operations::progressive_tax(site, rows, &value)?
                    }
                    PointContinuation::Forward => value,
                };
                visiting.remove(&parent);
                self.cache.insert(parent, value.clone());
                completed = parent;
            }
            return Ok(value);
        }
    }
}

impl<'g, S, T, M> Runtime<'g, S, T, M> {
    pub(crate) fn check_require(&mut self, ids: &[&str]) -> Result<(), EvalError>
    where
        S: Scalar,
        M: EvaluationMeter<'g>,
        Graph<S, T>: EvaluationGraph<S>,
    {
        let result = self.check_require_inner(ids);
        if result.is_err() {
            self.cache.clear();
        }
        result
    }

    fn check_require_inner(&mut self, ids: &[&str]) -> Result<(), EvalError>
    where
        S: Scalar,
        M: EvaluationMeter<'g>,
        Graph<S, T>: EvaluationGraph<S>,
    {
        let graph = self.graph;
        'requested: for &id in ids {
            self.charge_require(id, 1)?;
            let mut selected = None;
            for rule in &graph.invariants {
                self.charge_require(id, 1)?;
                if let Invariant::Require { id: name, .. } = rule {
                    if name == id {
                        selected = Some(rule);
                        break;
                    }
                }
            }
            let Some(Invariant::Require {
                statuses,
                when_present,
                when_true,
                predicates,
                message,
                ..
            }) = selected
            else {
                return Err(EvalError::UnknownInvariant(id.to_owned()));
            };
            self.charge_require(id, statuses.len() as u64)?;
            if !statuses.contains(&self.filing_status) {
                continue;
            }
            for fact in when_present {
                self.charge_require(id, 1)?;
                if !self.present(*fact) {
                    continue 'requested;
                }
            }
            for fact in when_true {
                self.charge_require(id, 1)?;
                if self.resolve(*fact)?.safe_integer() != Some(1) {
                    continue 'requested;
                }
            }
            for predicate in predicates {
                let left = self.require_integer(id, &predicate.left)?;
                let right = self.require_integer(id, &predicate.right)?;
                self.charge_require(id, 1)?;
                if !predicate.op.compare(left, right) {
                    return Err(EvalError::InvariantFailed {
                        id: id.to_owned(),
                        message: message.clone(),
                        left,
                        right,
                        op: predicate.op,
                    });
                }
            }
        }
        Ok(())
    }

    fn charge_require(&self, id: &str, work: u64) -> Result<(), EvalError>
    where
        M: EvaluationMeter<'g>,
    {
        if self
            .meter
            .meter()
            .is_some_and(|meter| meter.charge(work).is_none())
        {
            Err(EvalError::InvariantResourceLimit(id.to_owned()))
        } else {
            Ok(())
        }
    }

    fn require_integer(&mut self, id: &str, root: &IntegerExpr) -> Result<i128, EvalError>
    where
        S: Scalar,
        M: EvaluationMeter<'g>,
        Graph<S, T>: EvaluationGraph<S>,
    {
        enum Step<'a> {
            Evaluate(&'a IntegerExpr),
            Sum(std::slice::Iter<'a, IntegerExpr>),
            Add,
            Subtract,
        }
        let invalid = |node| EvalError::InvariantIntegerDomain {
            id: id.to_owned(),
            node,
        };
        let mut stack = vec![Step::Evaluate(root)];
        let mut values = Vec::<i128>::new();
        while let Some(step) = stack.pop() {
            self.charge_require(id, 1)?;
            match step {
                Step::Evaluate(IntegerExpr::Integer { value }) => values.push(i128::from(*value)),
                Step::Evaluate(IntegerExpr::Node { node }) => {
                    values.push(
                        self.resolve(*node)?
                            .safe_integer()
                            .ok_or_else(|| invalid(Some(*node)))?,
                    );
                }
                Step::Evaluate(IntegerExpr::Sum { terms }) => {
                    values.push(0);
                    stack.push(Step::Sum(terms.iter()));
                }
                Step::Sum(mut terms) => {
                    if let Some(term) = terms.next() {
                        stack.push(Step::Sum(terms));
                        stack.push(Step::Add);
                        stack.push(Step::Evaluate(term));
                    }
                }
                Step::Evaluate(IntegerExpr::Subtract { left, right }) => {
                    stack.push(Step::Subtract);
                    stack.push(Step::Evaluate(right));
                    stack.push(Step::Evaluate(left));
                }
                Step::Add | Step::Subtract => {
                    let right = values.pop().expect("integer expression operand");
                    let left = values.pop().expect("integer expression operand");
                    let result = match step {
                        Step::Add => left.checked_add(right),
                        _ => left.checked_sub(right),
                    };
                    values.push(result.ok_or_else(|| invalid(None))?);
                }
            }
        }
        Ok(values.pop().expect("integer expression result"))
    }
}

impl<'g, S: Scalar, T, M: EvaluationMeter<'g>> ValueResolver<S> for Runtime<'g, S, T, M>
where
    Graph<S, T>: EvaluationGraph<S>,
{
    fn value(&mut self, id: NodeId) -> Result<S, EvalError> {
        self.resolve(id)
    }

    fn input(&mut self, id: NodeId) -> Result<S, EvalError> {
        self.graph
            .source_value(&self.inputs, self.filing_status, id)
    }

    fn present(&self, id: NodeId) -> bool {
        self.inputs.contains_key(&id)
    }
}

impl<S, T> Graph<S, T> {
    pub(crate) fn source_value(
        &self,
        inputs: &HashMap<NodeId, S, impl BuildHasher>,
        status: FilingStatus,
        id: NodeId,
    ) -> Result<S, EvalError>
    where
        S: Scalar,
    {
        if let Some(value) = inputs.get(&id) {
            return Ok(value.clone());
        }
        let Some(Op::Fact { spec }) = self.nodes.get(&id).map(|node| &node.op) else {
            return Ok(S::zero());
        };
        match spec.absence(status) {
            Absence::Zero => Ok(S::zero()),
            Absence::Required => Err(EvalError::RequiredFact(self.node_label(id))),
            Absence::Baseline { value } => Ok(operations::presence_value(value)),
        }
    }

    pub(crate) fn node_label(&self, id: NodeId) -> String {
        self.nodes
            .get(&id)
            .and_then(|node| node.name.clone())
            .unwrap_or_else(|| format!("node_{id}"))
    }

    pub(crate) fn writable_fact(&self, id: NodeId) -> Result<Option<&FactSpec>, EvalError> {
        let node = self.nodes.get(&id).ok_or(EvalError::NodeNotFound(id))?;
        if !self.has_fact_schema() {
            return Ok(None);
        }
        match &node.op {
            Op::Input | Op::Import { .. } => Ok(None),
            Op::Fact { spec } => Ok(Some(spec)),
            Op::Unimplemented { bead, .. } => Err(EvalError::StubWrite {
                name: self.node_label(id),
                bead: bead.clone(),
            }),
            _ => Err(EvalError::NonWritableNode(self.node_label(id))),
        }
    }

    pub(crate) fn validate_set(&self, id: NodeId, value: &S) -> Result<(), EvalError>
    where
        S: Scalar,
    {
        let fact = self.writable_fact(id)?;
        if let Some(spec) = fact {
            if !value.is_finite()
                || spec.requires_integer()
                    && !value
                        .safe_integer()
                        .is_some_and(|integer| spec.accepts_integer(integer))
            {
                return Err(EvalError::FactValueDomain {
                    name: self.node_label(id),
                    domain: spec.unit,
                });
            }
        }
        Ok(())
    }

    pub(crate) fn require_continuous_axis(&self, id: NodeId) -> Result<(), EvalError> {
        if self.has_fact_schema()
            && self
                .nodes
                .get(&id)
                .is_some_and(|node| matches!(&node.op, Op::Fact { spec } if spec.discrete()))
        {
            return Err(EvalError::DiscreteAxis(self.node_label(id)));
        }
        Ok(())
    }
}

/// A scenario for batch evaluation
#[derive(Debug, Clone)]
pub struct Scenario {
    pub filing_status: FilingStatus,
    pub inputs: HashMap<NodeId, f64>,
}

/// Results from evaluating a scenario
#[derive(Debug, Clone)]
pub struct ScenarioResult {
    pub outputs: HashMap<NodeId, f64>,
}

/// Evaluate multiple scenarios in parallel using Rayon (when available).
/// Each scenario gets its own Runtime instance; the Graph is shared.
pub fn eval_batch(
    graph: &Arc<Graph>,
    scenarios: &[Scenario],
    output_nodes: &[NodeId],
) -> Vec<Result<ScenarioResult, EvalError>> {
    #[cfg(feature = "parallel")]
    let iter = scenarios.par_iter();
    #[cfg(not(feature = "parallel"))]
    let iter = scenarios.iter();

    iter.map(|scenario| {
        let mut rt = Runtime::new(graph, scenario.filing_status);

        // Set all inputs for this scenario
        for (&node_id, &value) in &scenario.inputs {
            rt.set_by_id(node_id, value)?;
        }

        // Evaluate requested outputs
        let mut outputs = HashMap::new();
        for &output_id in output_nodes {
            let value = rt.eval_node(output_id)?;
            outputs.insert(output_id, value);
        }

        Ok(ScenarioResult { outputs })
    })
    .collect()
}

/// An evaluation error raised by one row of a batch, tagged with that row's
/// index so a caller can tell which scenario failed.
#[derive(Debug, Error)]
#[error("batch row {row}: {source}")]
pub struct BatchRowError {
    pub row: usize,
    #[source]
    pub source: EvalError,
}

/// Evaluate one scenario by name, with the same semantics as a single
/// `Runtime`: an unknown input name, a missing output, or any evaluation error
/// is returned rather than read as 0.
pub fn eval_named_scenario<'a>(
    graph: &Graph,
    filing_status: FilingStatus,
    named_inputs: &HashMap<String, f64>,
    output_names: impl ExactSizeIterator<Item = &'a str>,
) -> Result<HashMap<String, f64>, EvalError> {
    let mut rt = Runtime::new(graph, filing_status);
    for (name, &value) in named_inputs {
        rt.set(name, value)?;
    }

    let mut results = HashMap::with_capacity(output_names.len());
    for name in output_names {
        let value = rt.eval(name)?;
        results.insert(name.to_string(), value);
    }
    Ok(results)
}

/// Convenience version that takes named inputs/outputs
pub fn eval_batch_named(
    graph: &Arc<Graph>,
    scenarios: &[(FilingStatus, HashMap<String, f64>)],
    output_names: &[&str],
) -> Vec<Result<HashMap<String, f64>, EvalError>> {
    #[cfg(feature = "parallel")]
    let iter = scenarios.par_iter();
    #[cfg(not(feature = "parallel"))]
    let iter = scenarios.iter();

    iter.map(|(status, named_inputs)| {
        eval_named_scenario(graph, *status, named_inputs, output_names.iter().copied())
    })
    .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::graph::Node;
    use crate::graph::Op;

    fn simple_graph() -> Graph {
        let mut nodes = HashMap::new();
        nodes.insert(
            0,
            Node {
                id: 0,
                op: Op::Input,
                name: Some("income".to_string()),
            },
        );
        nodes.insert(
            1,
            Node {
                id: 1,
                op: Op::Literal { value: 12950.0 },
                name: Some("std_ded".to_string()),
            },
        );
        nodes.insert(
            2,
            Node {
                id: 2,
                op: Op::Sub { left: 0, right: 1 },
                name: Some("taxable".to_string()),
            },
        );
        nodes.insert(
            3,
            Node {
                id: 3,
                op: Op::Literal { value: 0.0 },
                name: Some("zero".to_string()),
            },
        );
        nodes.insert(
            4,
            Node {
                id: 4,
                op: Op::Max { left: 2, right: 3 },
                name: Some("taxable_floor".to_string()),
            },
        );

        Graph {
            meta: None,
            nodes: nodes.into(),
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0],
            outputs: vec![4],
            invariants: vec![],
        }
    }

    #[test]
    fn test_basic_eval() {
        let graph = simple_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        runtime.set("income", 50000.0).unwrap();
        let taxable = runtime.eval("taxable_floor").unwrap();
        assert_eq!(taxable, 50000.0 - 12950.0);
    }

    #[test]
    fn test_floor_at_zero() {
        let graph = simple_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        runtime.set("income", 5000.0).unwrap();
        let taxable = runtime.eval("taxable_floor").unwrap();
        assert_eq!(taxable, 0.0);
    }

    #[test]
    fn test_set_rejects_non_finite_inputs() {
        let graph = simple_graph();
        for bad in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
            let mut runtime = Runtime::new(&graph, FilingStatus::Single);
            let err = runtime.set("income", bad).unwrap_err();
            assert!(
                matches!(&err, EvalError::NonFiniteInput { name, .. } if name == "income"),
                "unexpected error for {bad}: {err:?}"
            );
            assert!(err.to_string().contains("income"));
            assert!(err.to_string().contains("finite"));
        }
    }

    #[test]
    fn test_rejected_set_keeps_previous_value() {
        let graph = simple_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        runtime.set("income", 50000.0).unwrap();
        assert!(runtime.set("income", f64::NAN).is_err());
        let taxable = runtime.eval("taxable_floor").unwrap();
        assert_eq!(taxable, 50000.0 - 12950.0);
    }

    #[test]
    fn test_set_reports_unknown_name_before_finiteness() {
        let graph = simple_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        let err = runtime.set("no_such_input", f64::NAN).unwrap_err();
        assert!(matches!(err, EvalError::InputNotSet(_)));
    }

    #[test]
    fn test_eval_batch_named_rejects_non_finite_scenario() {
        let graph = Arc::new(simple_graph());
        let scenarios = vec![
            (
                FilingStatus::Single,
                HashMap::from([("income".to_string(), 50000.0)]),
            ),
            (
                FilingStatus::Single,
                HashMap::from([("income".to_string(), f64::NAN)]),
            ),
        ];

        let results = eval_batch_named(&graph, &scenarios, &["taxable_floor"]);
        assert!(results[0].is_ok());
        assert!(matches!(results[1], Err(EvalError::NonFiniteInput { .. })));
    }

    fn ratio_graph() -> Graph {
        let mut nodes = HashMap::new();
        for (id, name) in [(0, "numerator"), (1, "denominator")] {
            nodes.insert(
                id,
                Node {
                    id,
                    op: Op::Input,
                    name: Some(name.to_string()),
                },
            );
        }
        nodes.insert(
            2,
            Node {
                id: 2,
                op: Op::Div { left: 0, right: 1 },
                name: Some("ratio".to_string()),
            },
        );
        nodes.insert(
            3,
            Node {
                id: 3,
                op: Op::BracketTax {
                    table: "absent_table".to_string(),
                    income: 0,
                },
                name: Some("tabled".to_string()),
            },
        );

        Graph {
            meta: None,
            nodes: nodes.into(),
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0, 1],
            outputs: vec![2],
            invariants: vec![],
        }
    }

    fn ratio_row(numerator: f64, denominator: f64) -> (FilingStatus, HashMap<String, f64>) {
        (
            FilingStatus::Single,
            HashMap::from([
                ("numerator".to_string(), numerator),
                ("denominator".to_string(), denominator),
            ]),
        )
    }

    #[test]
    fn batch_named_propagates_division_by_zero_on_the_failing_row_only() {
        let graph = Arc::new(ratio_graph());
        let rows = [
            ratio_row(10.0, 2.0),
            ratio_row(10.0, 0.0),
            ratio_row(9.0, 3.0),
        ];

        let results = eval_batch_named(&graph, &rows, &["ratio"]);

        assert_eq!(results[0].as_ref().unwrap()["ratio"], 5.0);
        assert!(matches!(results[1], Err(EvalError::DivisionByZero(2))));
        assert_eq!(results[2].as_ref().unwrap()["ratio"], 3.0);
    }

    #[test]
    fn batch_named_matches_single_runtime_errors() {
        let graph = Arc::new(ratio_graph());
        let mut single = Runtime::new(&graph, FilingStatus::Single);
        single.set("numerator", 10.0).unwrap();
        single.set("denominator", 0.0).unwrap();
        let single_err = single.eval("ratio").unwrap_err();

        let batch = eval_batch_named(&graph, &[ratio_row(10.0, 0.0)], &["ratio"]);
        let batch_err = batch.into_iter().next().unwrap().unwrap_err();

        assert_eq!(batch_err.to_string(), single_err.to_string());
    }

    #[test]
    fn batch_named_rejects_unknown_input_name() {
        let graph = Arc::new(ratio_graph());
        let (status, mut inputs) = ratio_row(10.0, 2.0);
        inputs.insert("numeratr".to_string(), 1.0);

        let results = eval_batch_named(&graph, &[(status, inputs)], &["ratio"]);

        assert!(matches!(&results[0], Err(EvalError::InputNotSet(name)) if name == "numeratr"));
    }

    #[test]
    fn batch_named_rejects_unknown_output_name() {
        let graph = Arc::new(ratio_graph());

        let results = eval_batch_named(&graph, &[ratio_row(10.0, 2.0)], &["ratio", "nope"]);

        assert!(matches!(&results[0], Err(EvalError::NodeNameNotFound(name)) if name == "nope"));
    }

    #[test]
    fn batch_named_propagates_missing_table() {
        let graph = Arc::new(ratio_graph());

        let results = eval_batch_named(&graph, &[ratio_row(10.0, 2.0)], &["tabled"]);

        assert!(
            matches!(&results[0], Err(EvalError::TableNotFound(name)) if name == "absent_table")
        );
    }

    #[test]
    fn batch_row_error_names_row_and_cause() {
        let err = BatchRowError {
            row: 7,
            source: EvalError::DivisionByZero(2),
        };

        assert_eq!(err.to_string(), "batch row 7: Division by zero at node 2");
    }
}

#[cfg(test)]
mod require_meter_tests {
    use super::*;
    use crate::exact_graph::ExactGraph;
    use crate::exact_limits::ExactLimits;
    use crate::qa_alloc;
    use serde_json::json;

    fn invariant_graph(rule_count: usize, sum_width: usize) -> String {
        let rules: Vec<_> = (0..rule_count)
            .map(|index| {
                json!({
                    "type": "require",
                    "id": format!("rule_{index}"),
                    "owner": "fixture",
                    "statuses": ["single"],
                    "when_present": [],
                    "when_true": [],
                    "predicates": [{
                        "op": "eq",
                        "left": {
                            "type": "sum",
                            "terms": vec![json!({"type": "integer", "value": "0"}); sum_width],
                        },
                        "right": {"type": "integer", "value": "0"}
                    }],
                    "message": "bounded work fixture"
                })
            })
            .collect();
        json!({"meta": {"schema_version": 3}, "nodes": {}, "outputs": [], "invariants": rules})
            .to_string()
    }

    #[test]
    fn require_selection_is_metered() {
        let limits = ExactLimits::default();
        let graph = ExactGraph::load(&invariant_graph(64, 0), limits).unwrap();
        let meter = WorkMeter::new(limits, 8);
        let mut runtime =
            Runtime::with_inputs(&graph.data, FilingStatus::Single, HashMap::new(), &meter);
        assert!(matches!(
            runtime.check_require(&["rule_63"]),
            Err(EvalError::InvariantResourceLimit(id)) if id == "rule_63"
        ));
    }

    #[test]
    fn require_flat_sum_does_not_allocate_for_unvisited_operands() {
        let limits = ExactLimits::default();
        let graph = ExactGraph::load(&invariant_graph(1, 4096), limits).unwrap();
        let meter = WorkMeter::new(limits, 8);
        let mut runtime =
            Runtime::with_inputs(&graph.data, FilingStatus::Single, HashMap::new(), &meter);
        let (result, allocations) = qa_alloc::measure(|| runtime.check_require(&["rule_0"]));
        assert!(matches!(
            result,
            Err(EvalError::InvariantResourceLimit(id)) if id == "rule_0"
        ));
        assert!(
            allocations.requested_bytes < 4096,
            "allocated {} bytes",
            allocations.requested_bytes
        );
    }

    #[test]
    fn version_three_schema_validation_uses_load_budget() {
        let limits = ExactLimits {
            load_work: 1,
            ..ExactLimits::default()
        };
        let error = ExactGraph::load(&invariant_graph(1, 64), limits).unwrap_err();
        assert_eq!(error.kind, "resource_limit");
    }
}
