use super::*;
use crate::exact_limits::OperationSite;
use crate::operation_math::Scalar;
use crate::operations::{
    certified::{self, DirectionError, Germ, PlanningResolver, TrueResolver},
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

#[derive(Clone, Copy, PartialEq, Eq)]
enum QueryKind {
    True,
    Planning,
}

struct Session<'a, 'g> {
    runtime: &'a ExactRuntime<'g>,
    meter: &'a WorkMeter,
    seeds: BTreeMap<NodeId, Exact>,
    true_cache: HashMap<NodeId, Germ<Exact>>,
    planning_cache: HashMap<NodeId, Option<Exact>>,
    stack: Vec<(NodeId, QueryKind)>,
    probe_depth: usize,
    journal: Vec<(NodeId, QueryKind)>,
    trace: Option<Trace>,
}

impl Session<'_, '_> {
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
            if !matches!(op, Some(Op::Input | Op::Import { .. })) {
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
        point: &HashMap<NodeId, Exact>,
        mode: Mode,
        tangent_only: bool,
    ) -> Result<DirectionalValue, QueryError> {
        if tangent_only {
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
        point: &HashMap<NodeId, Exact>,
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
                Op::Input | Op::Import { .. } | Op::Literal { .. } => {}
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
        if let Some(trace) = &mut self.trace {
            trace.true_requests.push(node);
        }
        self.meter.charge(1).ok_or(EvalError::ResourceLimit(node))?;
        if let Some(cached) = self.true_cache.get(&node) {
            return Ok(cached.clone());
        }
        let runtime = self.runtime;
        let graph = &runtime.graph.data;
        let op = &graph
            .nodes
            .get(&node)
            .ok_or(EvalError::NodeNotFound(node))?
            .op;
        self.enter(node, QueryKind::True)?;
        let site = OperationSite {
            node,
            meter: Some(self.meter),
        };
        let result = certified::true_germ(
            op,
            site,
            Context {
                graph,
                status: runtime.status,
            },
            self,
        );
        self.stack.pop();
        let result = result?;
        self.true_cache.insert(node, result.clone());
        if self.probe_depth != 0 {
            self.journal.push((node, QueryKind::True));
        }
        Ok(result)
    }

    fn resolve_planning(&mut self, node: NodeId) -> Result<Option<Exact>, DirectionError> {
        if let Some(trace) = &mut self.trace {
            trace.planning_requests.push(node);
        }
        self.meter.charge(1).ok_or(EvalError::ResourceLimit(node))?;
        if let Some(cached) = self.planning_cache.get(&node) {
            return Ok(cached.clone());
        }
        let germ = self.resolve_true(node)?;
        let runtime = self.runtime;
        let graph = &runtime.graph.data;
        let op = &graph
            .nodes
            .get(&node)
            .ok_or(EvalError::NodeNotFound(node))?
            .op;
        self.enter(node, QueryKind::Planning)?;
        let site = OperationSite {
            node,
            meter: Some(self.meter),
        };
        let result = certified::planning(
            op,
            site,
            Context {
                graph,
                status: runtime.status,
            },
            &germ,
            self,
        );
        self.stack.pop();
        let result = result?;
        self.planning_cache.insert(node, result.clone());
        if self.probe_depth != 0 {
            self.journal.push((node, QueryKind::Planning));
        }
        Ok(result)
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

impl TrueResolver<Exact> for Session<'_, '_> {
    fn germ(&mut self, node: NodeId) -> Result<Germ<Exact>, DirectionError> {
        self.resolve_true(node)
    }

    fn source(&mut self, node: NodeId) -> Result<(Exact, Exact), DirectionError> {
        Ok((
            self.runtime.graph.data.source_value(
                &self.runtime.inputs,
                self.runtime.status,
                node,
            )?,
            self.seed(node),
        ))
    }

    fn present(&self, fact: NodeId) -> bool {
        self.runtime.inputs.contains_key(&fact)
    }
}

impl PlanningResolver<Exact> for Session<'_, '_> {
    fn germ(&mut self, node: NodeId) -> Result<Germ<Exact>, DirectionError> {
        self.resolve_true(node)
    }

    fn tangent(&mut self, node: NodeId) -> Result<Option<Exact>, DirectionError> {
        self.resolve_planning(node)
    }

    fn source_tangent(&mut self, node: NodeId) -> Result<Exact, DirectionError> {
        Ok(self.seed(node))
    }

    fn probe(
        &mut self,
        node: NodeId,
        limit: &Exact,
        site: OperationSite<'_>,
    ) -> Result<Option<Exact>, DirectionError> {
        if let Some(trace) = &mut self.trace {
            trace.probe_requests.push(node);
            trace.probe_work.push(self.meter.spent());
        }
        let checkpoint = self.journal.len();
        self.probe_depth += 1;
        let result = (|| {
            let germ = self.resolve_true(node)?;
            if !germ.limit.eqv(limit, site)? {
                return Ok(None);
            }
            self.resolve_planning(node)
        })();
        self.probe_depth -= 1;
        if !matches!(result, Ok(Some(_))) {
            self.rollback(checkpoint);
        }
        if self.probe_depth == 0 {
            self.journal.clear();
        }
        match result {
            Err(ref error) if error.recoverable_probe() => Ok(None),
            other => other,
        }
    }
}
