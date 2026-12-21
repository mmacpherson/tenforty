use super::*;
use crate::eval::NodeMap;
use crate::exact_limits::OperationSite;
use crate::operation_math::Scalar;
use crate::operations::{
    certified::{
        continuation::{self, Continuation, Demand, Kind as QueryKind, Reply, Step},
        DirectionError, Germ, Motion,
    },
    partials_typed, Context, Mode,
};
use serde::Serialize;
use std::collections::{BTreeMap, HashSet};

#[derive(Default, Serialize)]
pub(super) struct Trace {
    point_requests: Vec<NodeId>,
    true_requests: Vec<NodeId>,
    planning_requests: Vec<NodeId>,
    probe_requests: Vec<NodeId>,
    probe_work: Vec<u64>,
    true_cache: Vec<NodeId>,
    planning_cache: Vec<NodeId>,
    work: u64,
    max_retained_cached_bits: u64,
    route: Option<&'static str>,
}

pub(super) struct Response<T> {
    pub result: Result<T, QueryError>,
    pub trace: Option<Trace>,
}

pub(super) enum QueryError {
    ShapeResourceLimit,
    Point(EvalError),
    Direction(DirectionError),
}

pub(super) struct DirectionalValue {
    pub point: Exact,
    pub germ: Option<Germ<Exact>>,
    pub tangent: Option<Exact>,
}

#[cfg(test)]
pub(super) fn query(
    runtime: &ExactRuntime<'_>,
    output: NodeId,
    group: &[NodeId],
    mode: Mode,
    trace: bool,
    tangent_only: bool,
) -> Response<DirectionalValue> {
    let response = query_batch(runtime, &[output], &[group], mode, trace, tangent_only);
    Response {
        result: response.result.map(|mut rows| rows.remove(0).remove(0)),
        trace: response.trace,
    }
}

pub(super) fn query_batch(
    runtime: &ExactRuntime<'_>,
    outputs: &[NodeId],
    groups: &[impl AsRef<[NodeId]>],
    mode: Mode,
    trace: bool,
    tangent_only: bool,
) -> Response<Vec<Vec<DirectionalValue>>> {
    let meter = WorkMeter::new(runtime.limits, runtime.limits.eval_work);
    query_batch_with_meter(runtime, outputs, groups, mode, trace, tangent_only, &meter)
}

pub(super) fn query_batch_with_meter(
    runtime: &ExactRuntime<'_>,
    outputs: &[NodeId],
    groups: &[impl AsRef<[NodeId]>],
    mode: Mode,
    trace: bool,
    tangent_only: bool,
    meter: &WorkMeter,
) -> Response<Vec<Vec<DirectionalValue>>> {
    let start_work = meter.spent();
    let mut session = Session {
        runtime,
        meter,
        seeds: BTreeMap::new(),
        prepared: None,
        true_cache: HashMap::new(),
        planning_cache: HashMap::new(),
        stack: Vec::new(),
        probe_depth: 0,
        journal: Vec::new(),
        trace: trace.then(Trace::default),
    };
    let result = session.run(outputs, groups, mode, tangent_only);
    if let Some(trace) = session.trace.as_mut() {
        trace.work = meter.spent() - start_work;
        trace.true_cache.extend(session.true_cache.keys().copied());
        trace.true_cache.sort_unstable();
        trace
            .planning_cache
            .extend(session.planning_cache.keys().copied());
        trace.planning_cache.sort_unstable();
    }
    Response {
        result,
        trace: session.trace,
    }
}

#[allow(dead_code)]
#[derive(Clone)]
pub(super) struct SourceSide {
    pub limit: Exact,
    pub true_tangent: Option<Exact>,
    pub motion: Motion,
    pub affine: Option<Exact>,
    pub planning_tangent: Option<Exact>,
    pub side_present: bool,
}

#[allow(dead_code)]
pub(super) struct PreparedDirection(pub Vec<(NodeId, SourceSide)>);

#[allow(dead_code)]
pub(super) fn query_prepared_with_meter(
    runtime: &ExactRuntime<'_>,
    outputs: &[NodeId],
    direction: &PreparedDirection,
    mode: Mode,
    trace: bool,
    tangent_only: bool,
    meter: &WorkMeter,
) -> Response<Vec<DirectionalValue>> {
    let start_work = meter.spent();
    let mut session = Session {
        runtime,
        meter,
        seeds: BTreeMap::new(),
        prepared: Some(BTreeMap::new()),
        true_cache: HashMap::new(),
        planning_cache: HashMap::new(),
        stack: Vec::new(),
        probe_depth: 0,
        journal: Vec::new(),
        trace: trace.then(Trace::default),
    };
    let result = (|| {
        for (node, side) in &direction.0 {
            let site = session.site(*node);
            meter
                .charge(1)
                .ok_or_else(|| QueryError::Direction(site.limit().into()))?;
            let op = runtime.graph.data.nodes.get(node).map(|entry| &entry.op);
            if !matches!(op, Some(Op::Input | Op::Import { .. }))
                && !matches!(op, Some(Op::Fact { .. }))
            {
                return Err(QueryError::Direction(DirectionError::InvalidSeed(*node)));
            }
            let bad = || QueryError::Direction(DirectionError::InvalidSeed(*node));
            if !side.side_present && !matches!(op, Some(Op::Fact { .. })) {
                return Err(bad());
            }
            runtime
                .graph
                .data
                .validate_set(*node, &side.limit)
                .map_err(|e| QueryError::Direction(e.into()))?;
            for value in std::iter::once(&side.limit)
                .chain(side.true_tangent.iter())
                .chain(side.affine.iter())
                .chain(side.planning_tangent.iter())
            {
                if value.bits() > meter.limits.value_bits {
                    return Err(QueryError::Direction(site.limit().into()));
                }
                meter
                    .charge_estimate(value.bits())
                    .ok_or_else(|| QueryError::Direction(site.limit().into()))?;
            }
            if let Some(affine) = &side.affine {
                let tangent = side.true_tangent.as_ref().ok_or_else(bad)?;
                if !affine
                    .eqv(tangent, site)
                    .map_err(|e| QueryError::Direction(e.into()))?
                {
                    return Err(bad());
                }
                let sign = affine
                    .compare(&Exact::zero(), site)
                    .map_err(|e| QueryError::Direction(e.into()))?
                    .ok_or_else(bad)?;
                let expected = if sign.is_gt() {
                    Motion::Above
                } else if sign.is_lt() {
                    Motion::Below
                } else {
                    Motion::Const
                };
                if side.motion != expected {
                    return Err(bad());
                }
            }
            if let Some(tangent) = &side.true_tangent {
                let sign = tangent
                    .compare(&Exact::zero(), site)
                    .map_err(|e| QueryError::Direction(e.into()))?
                    .ok_or_else(bad)?;
                if (sign.is_gt() && side.motion != Motion::Above)
                    || (sign.is_lt() && side.motion != Motion::Below)
                    || (side.motion == Motion::Const && !sign.is_eq())
                {
                    return Err(bad());
                }
            } else if side.motion == Motion::Const {
                return Err(bad());
            }
            if side.motion == Motion::Const {
                let affine = side.affine.as_ref().ok_or_else(bad)?;
                if !affine
                    .eqv(&Exact::zero(), site)
                    .map_err(|e| QueryError::Direction(e.into()))?
                {
                    return Err(bad());
                }
            }
            if matches!(op, Some(Op::Fact { spec }) if spec.requires_integer())
                && side.motion != Motion::Const
            {
                return Err(bad());
            }
            if matches!(op, Some(Op::Fact { spec }) if spec.discrete()) {
                if side.motion != Motion::Const {
                    return Err(bad());
                }
                if let Some(tangent) = &side.planning_tangent {
                    if !tangent
                        .eqv(&Exact::zero(), site)
                        .map_err(|e| QueryError::Direction(e.into()))?
                    {
                        return Err(bad());
                    }
                }
            }
            if !side.side_present {
                let default = runtime
                    .graph
                    .data
                    .source_value(&HashMap::new(), runtime.status, *node)
                    .map_err(|e| QueryError::Direction(e.into()))?;
                if !side
                    .limit
                    .eqv(&default, site)
                    .map_err(|e| QueryError::Direction(e.into()))?
                    || side.motion != Motion::Const
                {
                    return Err(bad());
                }
                if let Some(tangent) = &side.planning_tangent {
                    if !tangent
                        .eqv(&Exact::zero(), site)
                        .map_err(|e| QueryError::Direction(e.into()))?
                    {
                        return Err(bad());
                    }
                }
            }
            if session
                .prepared
                .as_mut()
                .expect("prepared direction")
                .insert(*node, side.clone())
                .is_some()
            {
                return Err(bad());
            }
        }
        for (&node, value) in &runtime.inputs {
            let site = session.site(node);
            meter
                .charge(1)
                .and_then(|()| meter.charge_estimate(value.bits()))
                .ok_or_else(|| QueryError::Direction(site.limit().into()))?;
        }
        session
            .run(outputs, &[&[][..]], mode, tangent_only)
            .map(|mut rows| rows.remove(0))
    })();
    if let Some(trace) = session.trace.as_mut() {
        trace.work = meter.spent() - start_work;
        trace.true_cache.extend(session.true_cache.keys().copied());
        trace.true_cache.sort_unstable();
        trace
            .planning_cache
            .extend(session.planning_cache.keys().copied());
        trace.planning_cache.sort_unstable();
    }
    Response {
        result,
        trace: session.trace,
    }
}

// Only one transition is in flight. Keep its reply inline to avoid allocating
// on every cache hit, including the repeated true-before-planning hit.
#[allow(clippy::large_enum_variant)]
enum Advance {
    Request(NodeId, QueryKind),
    Reply(Result<Reply, DirectionError>),
}

enum ProbeStage {
    Compare {
        caller: NodeId,
        candidate: NodeId,
        limit: Exact,
    },
    Candidate,
}

enum Frame<'g> {
    BeforePlanning(NodeId),
    Operation(NodeId, QueryKind, Continuation<'g>),
    Probe {
        checkpoint: usize,
        stage: ProbeStage,
    },
}

struct Session<'a, 'g> {
    runtime: &'a ExactRuntime<'g>,
    meter: &'a WorkMeter,
    seeds: BTreeMap<NodeId, Exact>,
    prepared: Option<BTreeMap<NodeId, SourceSide>>,
    true_cache: HashMap<NodeId, Germ<Exact>>,
    planning_cache: HashMap<NodeId, Option<Exact>>,
    stack: Vec<(NodeId, QueryKind)>,
    probe_depth: usize,
    journal: Vec<(NodeId, QueryKind)>,
    trace: Option<Trace>,
}

impl<'g> Session<'_, 'g> {
    fn run(
        &mut self,
        outputs: &[NodeId],
        groups: &[impl AsRef<[NodeId]>],
        mode: Mode,
        tangent_only: bool,
    ) -> Result<Vec<Vec<DirectionalValue>>, QueryError> {
        // Account for the query, point records, group records and result cells
        // before allocating any of them, including queries with an empty axis.
        let charge_shape = || {
            let outputs = u64::try_from(outputs.len()).ok()?;
            let groups = u64::try_from(groups.len()).ok()?;
            let records = outputs
                .checked_mul(groups)?
                .checked_add(outputs)?
                .checked_add(groups)?
                .checked_add(1)?;
            self.meter.charge(records)
        };
        charge_shape().ok_or(QueryError::ShapeResourceLimit)?;
        let seeds = groups
            .iter()
            .map(|group| self.normalize_group(group.as_ref()))
            .collect::<Result<Vec<_>, _>>()?;
        let mut point = Runtime::with_inputs(
            &self.runtime.graph.data,
            self.runtime.status,
            self.runtime.inputs.clone(),
            self.meter,
        );
        point.requests = self.trace.as_ref().map(|_| Vec::new());
        let values = outputs
            .iter()
            .map(|&output| point.resolve(output))
            .collect::<Result<Vec<_>, _>>();
        if let (Some(trace), Some(requests)) = (&mut self.trace, point.requests.take()) {
            trace.point_requests = requests;
        }
        let values = values.map_err(QueryError::Point)?;
        let mut results = Vec::new();
        for seeds in seeds {
            self.seeds = seeds;
            self.true_cache.clear();
            self.planning_cache.clear();
            let row = outputs
                .iter()
                .zip(&values)
                .map(|(&output, value)| {
                    self.query_at(
                        output,
                        value.clone(),
                        point.point_cache(),
                        mode,
                        tangent_only,
                    )
                })
                .collect::<Result<Vec<_>, _>>()?;
            if let Some(trace) = self.trace.as_mut() {
                // Sample retained records at completed group boundaries, without
                // counting retired speculative entries or arithmetic intermediates.
                let peak = self
                    .true_cache
                    .values()
                    .flat_map(|germ| {
                        [
                            Some(&germ.limit),
                            germ.tangent.as_ref(),
                            germ.affine.as_ref(),
                        ]
                    })
                    .flatten()
                    .chain(self.planning_cache.values().filter_map(Option::as_ref))
                    .chain(point.point_cache().values())
                    .chain(row.iter().filter_map(|value| value.tangent.as_ref()))
                    .map(Exact::bits)
                    .max()
                    .unwrap_or(0);
                trace.max_retained_cached_bits = trace.max_retained_cached_bits.max(peak);
            }
            results.push(row);
        }
        Ok(results)
    }

    fn normalize_group(&self, group: &[NodeId]) -> Result<BTreeMap<NodeId, Exact>, QueryError> {
        let mut seeds = BTreeMap::new();
        for &node in group {
            let site = self.site(node);
            self.meter
                .charge(1)
                .ok_or_else(|| QueryError::Direction(site.limit().into()))?;
            let op = self.runtime.graph.data.nodes.get(&node).map(|n| &n.op);
            if !matches!(op, Some(Op::Input | Op::Import { .. }))
                && !matches!(op, Some(Op::Fact { spec }) if !spec.discrete())
            {
                return Err(QueryError::Direction(DirectionError::InvalidSeed(node)));
            }
            let previous = seeds.get(&node).cloned().unwrap_or_else(Exact::zero);
            let seed = previous
                .add(&Exact::one(), site)
                .map_err(|e| QueryError::Direction(e.into()))?;
            seeds.insert(node, seed);
        }
        Ok(seeds)
    }

    fn query_at(
        &mut self,
        output: NodeId,
        value: Exact,
        point: &NodeMap<Exact>,
        mode: Mode,
        tangent_only: bool,
    ) -> Result<DirectionalValue, QueryError> {
        if tangent_only && self.prepared.is_none() {
            let smooth = self
                .smooth_tangent(output, point)
                .map_err(|error| QueryError::Direction(error.into()))?;
            if let Some(tangent) = smooth {
                if let Some(trace) = &mut self.trace {
                    trace.route = Some("smooth");
                }
                return Ok(DirectionalValue {
                    point: value,
                    germ: None,
                    tangent: Some(tangent),
                });
            }
        }
        if let Some(trace) = &mut self.trace {
            trace.route = Some("composed");
        }
        let germ = self.resolve_true(output).map_err(QueryError::Direction)?;
        let tangent = match mode {
            Mode::True => germ.tangent.clone(),
            Mode::Planning => self
                .resolve_planning(output)
                .map_err(QueryError::Direction)?,
        };
        Ok(DirectionalValue {
            point: value,
            germ: Some(germ),
            tangent,
        })
    }

    /// Admit only strict smooth algebra and the selected status branch.
    /// A potentially jumping op routes the query to composition even when
    /// its ordinary point adjoint would be zero.
    fn smooth_tangent(
        &self,
        output: NodeId,
        point: &NodeMap<Exact>,
    ) -> Result<Option<Exact>, EvalError> {
        let graph = &self.runtime.graph.data;
        let status = self.runtime.status;
        let mut visited = HashSet::new();
        let mut order = Vec::new();
        let mut pending = vec![(output, false)];
        while let Some((id, exit)) = pending.pop() {
            self.meter.charge(1).ok_or(EvalError::ResourceLimit(id))?;
            if exit {
                order.push(id);
                continue;
            }
            if !visited.insert(id) {
                continue;
            }
            let op = &graph.nodes.get(&id).ok_or(EvalError::NodeNotFound(id))?.op;
            pending.push((id, true));
            match *op {
                Op::Input
                | Op::Import { .. }
                | Op::Literal { .. }
                | Op::Fact { .. }
                | Op::Present { .. }
                | Op::Unimplemented { .. } => {}
                Op::Neg { arg } => pending.push((arg, false)),
                Op::Add { left, right }
                | Op::Sub { left, right }
                | Op::Mul { left, right }
                | Op::Div { left, right } => {
                    pending.push((right, false));
                    pending.push((left, false));
                }
                Op::ByStatus { ref values } => pending.push((*values.get(status), false)),
                _ => return Ok(None),
            }
        }
        let mut adjoints = HashMap::from([(output, Exact::one())]);
        for id in order.into_iter().rev() {
            self.meter.charge(1).ok_or(EvalError::ResourceLimit(id))?;
            let Some(adjoint) = adjoints.get(&id).cloned() else {
                continue;
            };
            let op = &graph.nodes[&id].op;
            let site = self.site(id);
            if adjoint.eqv(&Exact::zero(), site)? {
                continue;
            }
            // Only the binary local partials inspect point operands in this cone.
            if matches!(op, Op::Mul { .. } | Op::Div { .. }) {
                self.meter.charge(2).ok_or_else(|| site.limit())?;
            }
            partials_typed(
                op,
                site,
                Context { graph, status },
                |child| point[&child].clone(),
                |child, partial| {
                    self.meter
                        .charge(1)
                        .ok_or(EvalError::ResourceLimit(child))?;
                    let current = adjoints.get(&child).cloned().unwrap_or_else(Exact::zero);
                    let sum = partial.accumulate_at(site, &adjoint, &current)?;
                    adjoints.insert(child, sum);
                    Ok(())
                },
            )?;
        }
        let site = self.site(output);
        let mut total = Exact::zero();
        for (node, seed) in &self.seeds {
            self.meter.charge(1).ok_or_else(|| site.limit())?;
            if let Some(adjoint) = adjoints.get(node) {
                total = total.add(&adjoint.mul(seed, site)?, site)?;
            }
        }
        Ok(Some(total))
    }

    fn site(&self, node: NodeId) -> OperationSite<'_> {
        OperationSite {
            node,
            meter: Some(self.meter),
        }
    }

    fn enter(&mut self, node: NodeId, kind: QueryKind) -> Result<(), EvalError> {
        if self.stack.len() >= self.meter.limits.depth {
            return Err(EvalError::ResourceLimit(node));
        }
        if let Some(start) = self.stack.iter().position(|entry| *entry == (node, kind)) {
            let cycle = self.stack[start..]
                .iter()
                .map(|(id, _)| *id)
                .chain([node])
                .map(|id| {
                    self.runtime
                        .graph
                        .data
                        .nodes
                        .get(&id)
                        .and_then(|n| n.name.clone())
                        .unwrap_or_else(|| format!("node_{id}"))
                })
                .collect();
            return Err(EvalError::CycleDetected(cycle));
        }
        self.stack.push((node, kind));
        Ok(())
    }

    fn resolve_true(&mut self, node: NodeId) -> Result<Germ<Exact>, DirectionError> {
        self.resolve_proof(node, QueryKind::True).map(Reply::germ)
    }

    fn resolve_planning(&mut self, node: NodeId) -> Result<Option<Exact>, DirectionError> {
        self.resolve_proof(node, QueryKind::Planning)
            .map(Reply::tangent)
    }

    fn proof_context(&self) -> Context<'g, ExactGraphData> {
        Context {
            graph: &self.runtime.graph.data,
            status: self.runtime.status,
        }
    }

    fn resolve_proof(&mut self, root: NodeId, kind: QueryKind) -> Result<Reply, DirectionError> {
        let mut frames = Vec::new();
        let mut advance = Advance::Request(root, kind);
        loop {
            advance = match advance {
                Advance::Request(node, kind) => match self.request_proof(node, kind, &mut frames) {
                    Ok(next) => next,
                    Err(error) => Advance::Reply(Err(error)),
                },
                Advance::Reply(result) => match frames.pop() {
                    None => return result,
                    Some(Frame::BeforePlanning(node)) => match result {
                        Ok(reply) => match self.start_planning(node, reply.germ(), &mut frames) {
                            Ok(next) => next,
                            Err(error) => Advance::Reply(Err(error)),
                        },
                        Err(error) => Advance::Reply(Err(error)),
                    },
                    Some(Frame::Operation(node, kind, continuation)) => {
                        let step = result.and_then(|reply| {
                            let context = self.proof_context();
                            let op = &context.graph.nodes[&node].op;
                            continuation.resume(op, self.site(node), context, reply)
                        });
                        self.apply_step(node, kind, step, &mut frames)
                    }
                    Some(Frame::Probe { checkpoint, stage }) => {
                        self.resume_probe(checkpoint, stage, result, &mut frames)
                    }
                },
            };
        }
    }

    fn request_proof(
        &mut self,
        node: NodeId,
        kind: QueryKind,
        frames: &mut Vec<Frame<'g>>,
    ) -> Result<Advance, DirectionError> {
        if let Some(trace) = &mut self.trace {
            match kind {
                QueryKind::True => trace.true_requests.push(node),
                QueryKind::Planning => trace.planning_requests.push(node),
            }
        }
        self.meter.charge(1).ok_or(EvalError::ResourceLimit(node))?;
        match kind {
            QueryKind::True => {
                if let Some(cached) = self.true_cache.get(&node) {
                    return Ok(Advance::Reply(Ok(Reply::True(cached.clone()))));
                }
                let context = self.proof_context();
                let op = &context
                    .graph
                    .nodes
                    .get(&node)
                    .ok_or(EvalError::NodeNotFound(node))?
                    .op;
                self.enter(node, kind)?;
                if let Some(side) = self.prepared.as_ref().and_then(|sides| sides.get(&node)) {
                    let germ = Germ::prepared(
                        side.limit.clone(),
                        side.true_tangent.clone(),
                        side.motion,
                        side.affine.clone(),
                    );
                    return Ok(self.apply_step(
                        node,
                        kind,
                        Ok(Step::Done(Reply::True(germ))),
                        frames,
                    ));
                }
                let step = continuation::start_true(
                    op,
                    self.site(node),
                    context,
                    || {
                        let value = self.runtime.graph.data.source_value(
                            &self.runtime.inputs,
                            self.runtime.status,
                            node,
                        )?;
                        Ok((value, self.seed(node)))
                    },
                    |fact| {
                        self.prepared
                            .as_ref()
                            .and_then(|sides| sides.get(&fact))
                            .map_or_else(
                                || self.runtime.inputs.contains_key(&fact),
                                |side| side.side_present,
                            )
                    },
                );
                Ok(self.apply_step(node, kind, step, frames))
            }
            QueryKind::Planning => {
                if let Some(cached) = self.planning_cache.get(&node) {
                    return Ok(Advance::Reply(Ok(Reply::Planning(cached.clone()))));
                }
                // This continuation is not an active planning frame yet.
                frames.push(Frame::BeforePlanning(node));
                Ok(Advance::Request(node, QueryKind::True))
            }
        }
    }

    fn start_planning(
        &mut self,
        node: NodeId,
        germ: Germ<Exact>,
        frames: &mut Vec<Frame<'g>>,
    ) -> Result<Advance, DirectionError> {
        let context = self.proof_context();
        let op = &context
            .graph
            .nodes
            .get(&node)
            .ok_or(EvalError::NodeNotFound(node))?
            .op;
        self.enter(node, QueryKind::Planning)?;
        if let Some(side) = self.prepared.as_ref().and_then(|sides| sides.get(&node)) {
            return Ok(self.apply_step(
                node,
                QueryKind::Planning,
                Ok(Step::Done(Reply::Planning(side.planning_tangent.clone()))),
                frames,
            ));
        }
        let step = continuation::start_planning(op, context, germ, || self.seed(node));
        Ok(self.apply_step(node, QueryKind::Planning, step, frames))
    }

    fn apply_step(
        &mut self,
        node: NodeId,
        kind: QueryKind,
        step: Result<Step<'g>, DirectionError>,
        frames: &mut Vec<Frame<'g>>,
    ) -> Advance {
        match step {
            Ok(Step::Await(demand, continuation)) => {
                frames.push(Frame::Operation(node, kind, continuation));
                match demand {
                    Demand::Node(child, mode) => Advance::Request(child, mode),
                    Demand::Probe(candidate, limit) => {
                        if let Some(trace) = &mut self.trace {
                            trace.probe_requests.push(candidate);
                            trace.probe_work.push(self.meter.spent());
                        }
                        self.probe_depth += 1;
                        frames.push(Frame::Probe {
                            checkpoint: self.journal.len(),
                            stage: ProbeStage::Compare {
                                caller: node,
                                candidate,
                                limit,
                            },
                        });
                        Advance::Request(candidate, QueryKind::True)
                    }
                }
            }
            Ok(Step::Done(reply)) => {
                self.stack.pop();
                match &reply {
                    Reply::True(germ) => {
                        self.true_cache.insert(node, germ.clone());
                    }
                    Reply::Planning(tangent) => {
                        self.planning_cache.insert(node, tangent.clone());
                    }
                };
                if self.probe_depth != 0 {
                    self.journal.push((node, kind));
                }
                Advance::Reply(Ok(reply))
            }
            Err(error) => {
                self.stack.pop();
                Advance::Reply(Err(error))
            }
        }
    }

    fn resume_probe(
        &mut self,
        checkpoint: usize,
        stage: ProbeStage,
        result: Result<Reply, DirectionError>,
        frames: &mut Vec<Frame<'g>>,
    ) -> Advance {
        let outcome = match (stage, result) {
            (_, Err(error)) => Err(error),
            (ProbeStage::Candidate, Ok(reply)) => Ok(reply.tangent()),
            (
                ProbeStage::Compare {
                    caller,
                    candidate,
                    limit,
                },
                Ok(reply),
            ) => match reply.germ().limit.eqv(&limit, self.site(caller)) {
                Ok(true) => {
                    frames.push(Frame::Probe {
                        checkpoint,
                        stage: ProbeStage::Candidate,
                    });
                    return Advance::Request(candidate, QueryKind::Planning);
                }
                Ok(false) => Ok(None),
                Err(error) => Err(error.into()),
            },
        };
        self.probe_depth -= 1;
        if !matches!(outcome, Ok(Some(_))) {
            self.rollback(checkpoint);
        }
        if self.probe_depth == 0 {
            self.journal.clear();
        }
        let outcome = match outcome {
            Err(ref error) if error.recoverable_probe() => Ok(None),
            other => other,
        };
        Advance::Reply(outcome.map(Reply::Planning))
    }

    fn seed(&self, node: NodeId) -> Exact {
        self.seeds.get(&node).cloned().unwrap_or_else(Exact::zero)
    }

    fn rollback(&mut self, checkpoint: usize) {
        for (node, mode) in self.journal.drain(checkpoint..) {
            match mode {
                QueryKind::True => {
                    self.true_cache.remove(&node);
                }
                QueryKind::Planning => {
                    self.planning_cache.remove(&node);
                }
            }
        }
    }
}

#[cfg(test)]
#[path = "prepared_direction_tests.rs"]
mod prepared_direction_tests;
