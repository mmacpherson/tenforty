//! Opt-in comparison of the point and the planning pass. No trace data lives
//! on an evaluator. Each request starts with the caller's inputs and cold caches.
use crate::eval::{EvalError, EvaluationGraph, EvaluationMeter, NodeMap, NodeSet, Runtime};
use crate::exact_limits::OperationSite;
use crate::exact_number::Exact;
use crate::graph::{FilingStatus, Graph, NodeId, Op, TaxTableQuantizeMode};
use crate::operation_math::Scalar;
use crate::operations::{self, BracketView, Context, DirectionResolver, Jet, Mode, Tangent};
use std::cmp::Ordering::{Equal, Greater, Less};
use std::collections::{BTreeMap, HashMap, HashSet};

// Each phase has (operation, operand ordering or boundary, selected node or
// zero-based band). Keep the index, not a rounded view of a monetary value.
type Decision = (&'static str, &'static str, String);
pub(crate) type Trace = BTreeMap<NodeId, BTreeMap<&'static str, Decision>>;
type Key = (NodeId, Mode);

fn describe<S: Scalar, T>(
    graph: &Graph<S, T>,
    status: FilingStatus,
    site: OperationSite<'_>,
    selected: Option<NodeId>,
    parents: &mut NodeMap<Vec<NodeId>>,
    present: impl Fn(NodeId) -> bool,
    read: impl Fn(NodeId, bool) -> Result<Jet<S>, EvalError>,
) -> Result<Option<Decision>, EvalError>
where
    Graph<S, T>: EvaluationGraph<S>,
{
    use crate::operations::Tables;
    let zero = S::zero();
    let order = |x: &S, y: &S| x.compare(y, site)?.ok_or_else(|| site.limit());
    let label = |cmp| match cmp {
        Less => "lt",
        Equal => "eq",
        Greater => "gt",
    };
    let val = |id| read(id, false).map(|j| j.0);
    let op = &graph
        .nodes
        .get(&site.node)
        .ok_or(EvalError::NodeNotFound(site.node))?
        .op;
    // Only connect the selected status/conditional arm. A node can also
    // be reached independently from some other part of this output.
    let mut link = |dep| parents.entry(dep).or_default().push(site.node);
    match op {
        Op::ByStatus { values } => link(*values.get(status)),
        Op::IfPositive {
            cond,
            then,
            otherwise,
        } => {
            link(*cond);
            link(match selected {
                Some(arm) => arm,
                None if val(*cond)?.gt(&zero, site)? => *then,
                None => *otherwise,
            });
        }
        _ => op.dependencies().into_iter().for_each(link),
    }
    // Exhaustive on purpose. Adding an operation must classify its decisions.
    let decision = match op {
        Op::Input
        | Op::Fact { .. }
        | Op::Unimplemented { .. }
        | Op::Literal { .. }
        | Op::Import { .. }
        | Op::Add { .. }
        | Op::Sub { .. }
        | Op::Mul { .. }
        | Op::Neg { .. } => return Ok(None),
        Op::Div { right, .. } => ("div", label(order(&val(*right)?, &zero)?), "defined".into()),
        Op::Present { fact } => ("present", "", present(*fact).to_string()),
        Op::ByStatus { values } => ("status", "", values.get(status).to_string()),
        Op::IfPositive {
            cond,
            then,
            otherwise,
        } => {
            let cmp = order(&val(*cond)?, &zero)?;
            (
                "positive",
                label(cmp),
                selected
                    .unwrap_or(if cmp == Greater { *then } else { *otherwise })
                    .to_string(),
            )
        }
        Op::Min { left, right } | Op::Max { left, right } => {
            let cmp = order(&val(*left)?, &val(*right)?)?;
            let max = matches!(op, Op::Max { .. });
            let left_wins = if max { cmp != Less } else { cmp != Greater };
            (
                if max { "max" } else { "min" },
                label(cmp),
                selected
                    .unwrap_or(if left_wins { *left } else { *right })
                    .to_string(),
            )
        }
        Op::Floor { arg } | Op::TaxTableQuantize { arg, .. } => {
            let mut position = val(*arg)?;
            let kind = if let Op::TaxTableQuantize { step, mode, .. } = op {
                position = position.quotient(step, site)?;
                match mode {
                    TaxTableQuantizeMode::Round => {
                        position = position.add(&S::half(), site)?;
                        "round"
                    }
                    TaxTableQuantizeMode::Floor => "table",
                }
            } else {
                "floor"
            };
            let mut band = position.floor(site)?;
            let cmp = order(&position, &band)?;
            if cmp == Equal {
                let (_, Tangent(motion)) = read(*arg, true)?;
                if motion.lt(&zero, site)? {
                    band = band.sub(&S::one(), site)?;
                }
            }
            (
                kind,
                label(cmp),
                band.safe_integer().ok_or_else(|| site.limit())?.to_string(),
            )
        }
        Op::BracketTax { table, income } => {
            let (x, Tangent(dx)) = read(*income, false)?;
            let brackets = graph
                .brackets(status, table)
                .ok_or_else(|| EvalError::TableNotFound(table.clone()))?;
            let mut cmp = order(&x, &zero)?;
            let mut index = None;
            if cmp == Greater || (cmp == Equal && dx.gt(&zero, site)?) {
                let origin = cmp == Equal;
                for (i, b) in brackets.iter().enumerate() {
                    index = Some(i);
                    let Some(t) = b.threshold() else {
                        cmp = Less;
                        break;
                    };
                    cmp = order(&x, t)?;
                    if cmp != Greater {
                        if cmp == Equal && dx.gt(&zero, site)? && i + 1 < brackets.len() {
                            index = Some(i + 1);
                        }
                        break;
                    }
                }
                if origin {
                    cmp = Equal;
                }
            }
            (
                "bracket",
                label(cmp),
                index.map_or_else(|| "zero".into(), |i| i.to_string()),
            )
        }
        Op::PhaseOut {
            base,
            threshold,
            rate,
            agi,
        } => {
            let (x, Tangent(dx)) = read(*agi, false)?;
            let start = threshold.get(status);
            let cmp = order(&x, start)?;
            if cmp == Less || (cmp == Equal && dx.le(&zero, site)?) {
                ("phase_start", label(cmp), "full".into())
            } else {
                let rest = base.sub(&x.sub(start, site)?.mul(rate, site)?, site)?;
                let end = order(&rest, &zero)?;
                let declining =
                    end == Greater || (end == Equal && rate.mul(&dx, site)?.lt(&zero, site)?);
                (
                    "phase_end",
                    if cmp == Equal { "start" } else { label(end) },
                    if declining { "partial" } else { "zero" }.into(),
                )
            }
        }
    };
    Ok(Some(decision))
}

// An operation demands at most a few child jets. Suspend on a missing jet
// and retry from cached children. This also preserves lazy and failed probes
// without recursing on the Python caller's stack.
struct Pass<'a, S, T> {
    graph: &'a Graph<S, T>,
    status: FilingStatus,
    inputs: &'a NodeMap<S>,
    jets: HashMap<Key, Result<Jet<S>, EvalError>>,
    pending: Option<Key>,
    selected: Option<NodeId>,
}
impl<S: Scalar, T> DirectionResolver<S> for Pass<'_, S, T> {
    fn jet(&mut self, id: NodeId, mode: Mode) -> Result<Jet<S>, EvalError> {
        if let Some(j) = self.jets.get(&(id, mode)) {
            return j.clone();
        }
        self.pending = Some((id, mode));
        Err(EvalError::ResourceLimit(id))
    }
    fn input(&mut self, id: NodeId) -> Result<S, EvalError> {
        self.graph.source_value(self.inputs, self.status, id)
    }
    fn present(&self, id: NodeId) -> bool {
        self.inputs.contains_key(&id)
    }
    fn selected(&mut self, arm: NodeId) {
        self.selected = Some(arm)
    }
}

pub(crate) fn trace<'a, S: Scalar, T, M: EvaluationMeter<'a>>(
    graph: &'a Graph<S, T>,
    status: FilingStatus,
    inputs: &NodeMap<S>,
    meter: M,
    output: &str,
    axes: &[String],
) -> Result<Trace, EvalError>
where
    Graph<S, T>: EvaluationGraph<S>,
{
    let lookup = |name: &str| {
        graph
            .node_id_by_name(name)
            .ok_or_else(|| EvalError::NodeNameNotFound(name.to_owned()))
    };
    let root = lookup(output)?;
    let mut seeds = NodeMap::<S>::default();
    for name in axes {
        let id = lookup(name)?;
        graph.require_continuous_axis(id)?;
        let seed = seeds.entry(id).or_insert_with(S::zero);
        *seed = seed.add(
            &S::one(),
            OperationSite {
                node: id,
                meter: meter.meter(),
            },
        )?;
    }
    let site = |node| OperationSite {
        node,
        meter: meter.meter(),
    };
    let mut point = Runtime::with_inputs(
        graph,
        status,
        inputs.iter().map(|(&i, v)| (i, v.clone())),
        meter,
    );
    point.resolve(root)?;
    let mut result = Trace::new();
    let mut parents = NodeMap::default();
    let cache = point.point_cache();
    for &id in cache.keys() {
        if let Some(d) = describe(
            graph,
            status,
            site(id),
            None,
            &mut parents,
            |k| inputs.contains_key(&k),
            |k, _| {
                Ok((
                    cache.get(&k).ok_or(EvalError::NodeNotFound(k))?.clone(),
                    Tangent(S::zero()),
                ))
            },
        )? {
            result.entry(id).or_default().insert("point", d);
        }
    }
    if axes.is_empty() {
        return Ok(result);
    }
    planning_tangent(
        graph,
        status,
        inputs,
        meter,
        root,
        &seeds,
        |id, mode, pass| {
            if let Some(item) = describe(
                graph,
                status,
                site(id),
                pass.selected,
                &mut parents,
                |k| inputs.contains_key(&k),
                |k, actual| {
                    let child = (k, if actual { Mode::True } else { mode });
                    pass.jets
                        .get(&child)
                        .ok_or(EvalError::NodeNotFound(k))?
                        .clone()
                },
            )? {
                result.entry(id).or_default().insert(
                    if mode == Mode::True {
                        "true"
                    } else {
                        "planning"
                    },
                    item,
                );
            }
            Ok(())
        },
    )?;
    // Intersect output demand with forward reachability from the requested axes.
    let mut reached = NodeSet::default();
    let mut queue: Vec<_> = seeds.keys().copied().collect();
    while let Some(id) = queue.pop() {
        if reached.insert(id) {
            queue.extend(parents.remove(&id).unwrap_or_default());
        }
    }
    result.retain(|id, _| reached.contains(id));
    Ok(result)
}

/// The trace and the rate use the same suspended operations. An empty
/// observer avoids describing decisions or constructing the dependency map.
fn planning_tangent<'a, S: Scalar, T, M: EvaluationMeter<'a>>(
    graph: &'a Graph<S, T>,
    status: FilingStatus,
    inputs: &NodeMap<S>,
    meter: M,
    root: NodeId,
    seeds: &NodeMap<S>,
    mut observe: impl FnMut(NodeId, Mode, &Pass<'_, S, T>) -> Result<(), EvalError>,
) -> Result<S, EvalError>
where
    Graph<S, T>: EvaluationGraph<S>,
{
    let site = |node| OperationSite {
        node,
        meter: meter.meter(),
    };
    let mut pass = Pass {
        graph,
        status,
        inputs,
        jets: HashMap::new(),
        pending: None,
        selected: None,
    };
    let start = (root, Mode::Planning);
    let mut stack = vec![start];
    let mut active = HashSet::from([start]);
    while let Some(&key) = stack.last() {
        let (id, mode) = key;
        let here = site(id);
        if let Some(m) = here.meter {
            if stack.len() > m.limits.depth || m.charge(1).is_none() {
                return Err(here.limit());
            }
        }
        let op = &graph.nodes.get(&id).ok_or(EvalError::NodeNotFound(id))?.op;
        pass.selected = None;
        let mut jet =
            operations::trace_direction(op, here, Context { graph, status }, mode, &mut pass);
        if let Some(next) = pass.pending.take() {
            if !active.insert(next) {
                return Err(EvalError::CycleDetected(vec![graph.node_label(next.0)]));
            }
            stack.push(next);
            continue;
        }
        if let Ok((v, Tangent(d))) = &mut jet {
            *d = d.add(seeds.get(&id).unwrap_or(&S::zero()), here)?;
            if !v.is_finite() || !d.is_finite() {
                return Err(here.limit());
            }
            observe(id, mode, &pass)?;
        }
        active.remove(&key);
        stack.pop();
        pass.jets.insert(key, jet);
    }
    let (_, Tangent(rate)) = pass
        .jets
        .remove(&start)
        .ok_or(EvalError::NodeNotFound(root))??;
    Ok(rate)
}

pub(crate) fn planning_sum(
    graph: &crate::exact_graph::ExactGraph,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    meter: &crate::exact_limits::WorkMeter,
    outputs: &[NodeId],
    axes: &[NodeId],
) -> Result<Exact, EvalError> {
    let graph = &graph.data;
    let mut point = Runtime::with_inputs(
        graph,
        status,
        inputs.iter().map(|(&i, v)| (i, v.clone())),
        meter,
    );
    direction_sum(graph, status, inputs, meter, outputs, axes, |root| {
        point.resolve(root).map(drop)
    })
}

/// Resolve the common point once. The meter debits each direction for
/// the same root set, including dependencies shared between outputs.
pub(crate) fn planning_rates(
    graph: &crate::exact_graph::ExactGraph,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    outputs: &[NodeId],
    groups: &[Vec<NodeId>],
) -> Vec<Option<f64>> {
    use crate::exact_limits::WorkMeter;
    let limits = graph.limits;
    let meter = WorkMeter::new(limits, limits.eval_work);
    let graph = &graph.data;
    let mut point = Runtime::with_inputs(
        graph,
        status,
        inputs.iter().map(|(&i, v)| (i, v.clone())),
        &meter,
    );
    for &root in outputs {
        if point.resolve(root).is_err() {
            // The caller checks individual output errors before returning
            // missing directions, as for a scalar planning failure.
            return vec![None; groups.len()];
        }
    }
    let remaining = limits.eval_work - meter.spent();
    groups
        .iter()
        .map(|axes| {
            if axes.is_empty() {
                return None;
            }
            let budget = WorkMeter::new(limits, remaining);
            let rate =
                direction_sum(graph, status, inputs, &budget, outputs, axes, |_| Ok(())).ok()?;
            rate.to_f64(&budget).ok()
        })
        .collect()
}

fn direction_sum(
    graph: &crate::exact_graph::ExactGraphData,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    meter: &crate::exact_limits::WorkMeter,
    outputs: &[NodeId],
    axes: &[NodeId],
    mut check_point: impl FnMut(NodeId) -> Result<(), EvalError>,
) -> Result<Exact, EvalError> {
    let site = |node| OperationSite {
        node,
        meter: Some(meter),
    };
    let mut seeds = NodeMap::default();
    for &id in axes {
        graph.require_continuous_axis(id)?;
        graph.writable_fact(id)?;
        if !graph.inputs.contains(&id) {
            return Err(EvalError::NonWritableNode(graph.node_label(id)));
        }
        let seed = seeds.entry(id).or_insert_with(Exact::zero);
        *seed = seed.add(&Exact::one(), site(id))?;
    }
    let mut sum = Exact::zero();
    for &root in outputs {
        // At a jump the point and its right limit can visit different arms.
        // Both must be defined for a planning rate at this return.
        check_point(root)?;
        let d = planning_tangent(graph, status, inputs, meter, root, &seeds, |_, _, _| Ok(()))?;
        sum = sum.add(&d, site(root))?;
    }
    Ok(sum)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exact_graph::ExactGraph;
    use crate::exact_limits::{ExactLimits, WorkMeter};
    use serde_json::json;

    #[test]
    fn every_group_pays_the_full_scalar_cost_including_point_and_conversion() {
        let source = json!({
            "meta":{"schema_version":2},
            "inputs":[0],"outputs":[1],
            "nodes":{
                "0":{"id":0,"name":"x","op":{"type":"input"}},
                "1":{"id":1,"name":"y","op":{"type":"add","left":0,"right":0}}
            }
        })
        .to_string();
        let limits = ExactLimits::default();
        let mut graph = ExactGraph::load(&source, limits).unwrap();
        let status = FilingStatus::Single;
        let mut inputs = NodeMap::default();
        inputs.insert(0, Exact::one());
        let outputs = [1, 0];
        let meter = WorkMeter::new(limits, limits.eval_work);
        let rate = planning_sum(&graph, status, &inputs, &meter, &outputs, &[0]).unwrap();
        assert_eq!(rate.to_f64(&meter).unwrap(), 3.);
        let groups = [vec![0], vec![0, 0], vec![0]];
        graph.limits.eval_work = meter.spent();
        assert_eq!(
            planning_rates(&graph, status, &inputs, &outputs, &groups),
            [Some(3.), None, Some(3.)]
        );
        graph.limits.eval_work -= 1;
        assert_eq!(
            planning_rates(&graph, status, &inputs, &outputs, &groups),
            [None, None, None]
        );
    }

    #[test]
    fn exact_direction_distinguishes_a_tie_from_a_strict_comparison() {
        let source = json!({
            "meta":{"schema_version":2},
            "inputs":[0],"outputs":[4],
            "nodes":{
                "0":{"id":0,"name":"x","op":{"type":"input"}},
                "1":{"id":1,"op":{"type":"literal","value":{"n":"1","d":"10"}}},
                "2":{"id":2,"op":{"type":"literal","value":{"n":"3","d":"10"}}},
                "3":{"id":3,"op":{"type":"add","left":0,"right":1}},
                "4":{"id":4,"name":"y","op":{"type":"max","left":2,"right":3}}
            }
        })
        .to_string();
        let limits = ExactLimits::default();
        let graph = ExactGraph::load(&source, limits).unwrap();
        let meter = WorkMeter::new(limits, limits.eval_work);
        let mut inputs = NodeMap::default();
        inputs.insert(
            0,
            crate::exact_number::Exact::from_ratio(
                &crate::exact::RatioText {
                    n: "1".into(),
                    d: "5".into(),
                },
                &meter,
            )
            .unwrap(),
        );
        let t = trace(
            &graph.data,
            FilingStatus::Single,
            &inputs,
            &meter,
            "y",
            &["x".into()],
        )
        .unwrap();
        let rate = planning_sum(&graph, FilingStatus::Single, &inputs, &meter, &[4], &[0]).unwrap();
        assert_eq!(rate.to_f64(&meter).unwrap(), 1.);
        let exhausted = WorkMeter::new(limits, 0);
        assert!(matches!(
            planning_sum(
                &graph,
                FilingStatus::Single,
                &inputs,
                &exhausted,
                &[4],
                &[0]
            ),
            Err(EvalError::ResourceLimit(_))
        ));
        assert_eq!(t[&4]["point"], ("max", "eq", "2".into()));
        assert_eq!(t[&4]["planning"], ("max", "eq", "3".into()));
    }
}
