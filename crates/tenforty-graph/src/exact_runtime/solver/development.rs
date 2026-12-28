//! Single ordinary 2026 returns admitted by the private preparation helper.
//! The helper certifies the whole interval and supplies the graph's zero guards.
//! A production entry would also have to authenticate the graph and policy.
use super::*;
use crate::eval::NodeMap;
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
use serde_json::json;

const WAGES: &str = "wages_First";
const MEDICARE: &str = "wages_FirstMed";
const COVERED: &str = "us_schedule_se_L8a_w2_ss_wages";
const PROFIT: &str = "us_schedule_1_FirstBusiness";
const INTEREST: &str = "us_schedule_b_L1_interest";

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    axis: String,
    output: String,
    guards: Vec<String>,
    target: f64,
    lower: f64,
    max_trials: u32,
    probe: Option<f64>,
}

pub(super) struct Row {
    covered: Option<(NodeId, Exact)>,
    guards: Vec<NodeId>,
}

impl Row {
    pub(super) fn prepare<'g>(
        &self,
        mut snapshot: ExactRuntime<'g>,
        coordinate: &Exact,
        meter: &WorkMeter,
    ) -> Result<ExactRuntime<'g>, Failure> {
        if let Some((id, cap)) = &self.covered {
            let site = OperationSite {
                node: *id,
                meter: Some(meter),
            };
            let amount = if coordinate.lt(cap, site)? {
                coordinate
            } else {
                cap
            };
            meter
                .charge_estimate(amount.bits())
                .ok_or_else(|| site.limit())?;
            snapshot.graph.data.validate_set(*id, amount)?;
            snapshot.inputs.insert(*id, amount.clone());
        }
        Ok(snapshot)
    }

    pub(super) fn evaluate(
        &self,
        snapshot: ExactRuntime<'_>,
        output: NodeId,
        meter: &WorkMeter,
    ) -> Result<Exact, Failure> {
        let mut point = Runtime::with_inputs(
            &snapshot.graph.data,
            snapshot.status,
            snapshot.inputs,
            meter,
        );
        for &node in &self.guards {
            if !point.resolve(node)?.eqv(
                &Exact::zero(),
                OperationSite {
                    node,
                    meter: Some(meter),
                },
            )? {
                return Err(
                    Failure::Invalid("invalid_config", Some(node)).at_stage(ErrorStage::Invariant)
                );
            }
        }
        Ok(point.resolve(output)?)
    }

    pub(super) fn proposal(
        &self,
        solver: &Solver<'_, '_>,
        origin: &Trial,
        lower: f64,
        upper: f64,
    ) -> Result<Option<f64>, Failure> {
        let snapshot = solver.trial_runtime(&origin.coordinate)?;
        let mut axes = solver.axes.to_vec();
        let site = solver.site(solver.outputs[0]);
        if let Some((id, cap)) = &self.covered {
            if origin.coordinate.lt(cap, site)? {
                axes.push(*id);
            }
        }
        let slope = crate::decisions::planning_sum(
            snapshot.graph,
            snapshot.status,
            &snapshot.inputs.into_iter().collect(),
            solver.meter,
            solver.outputs,
            &axes,
        )?;
        if slope.eqv(&Exact::zero(), site)? {
            return Ok(None);
        }
        let next = origin
            .coordinate
            .sub(&origin.residual.quotient(&slope, site)?, site)?;
        let value = match next.to_f64(solver.meter) {
            Ok(value) => solver.config.coordinates.probe(value),
            Err("float_overflow") => return Ok(None),
            Err(_) => return Err(site.limit().into()),
        };
        Ok(((lower..=upper).contains(&value) && value != origin.candidate()).then_some(value))
    }
}

fn wire(trial: &Trial) -> serde_json::Value {
    json!({"coordinate":trial.coordinate.wire(),"residual":trial.residual.wire()})
}

fn search(
    graph: &ExactGraph,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    payload: &str,
) -> Result<String, Failure> {
    let bad = || invalid("invalid_config");
    if graph.data.meta.as_ref().and_then(|m| m.year) != Some(2026)
        || status != FilingStatus::Single
        || payload.len() > 8192
        || inputs.len() > 256
    {
        return Err(bad());
    }
    let req: Request = serde_json::from_str(payload).map_err(|_| bad())?;
    if req.max_trials > 128
        || req.guards.is_empty()
        || req.guards.len() > 64
        || !matches!(
            req.output.as_str(),
            "us_1040_L24a_total_tax" | "us_1040_L11a_agi"
        )
    {
        return Err(bad());
    }
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let id = |name: &str| graph.node_id(name).ok_or_else(bad);
    let output = id(&req.output)?;
    let site = OperationSite {
        node: output,
        meter: Some(&meter),
    };
    let input = |name: &str| inputs.get(&id(name)?).ok_or_else(bad);
    let active = input("us_form_8995_Active")?.eqv(&Exact::one(), site)?;
    let mut axes = vec![id(&req.axis)?];
    let mut covered = None;
    let upper = match req.axis.as_str() {
        WAGES => {
            axes.push(id(MEDICARE)?);
            if !input(WAGES)?.eqv(input(MEDICARE)?, site)? {
                return Err(bad());
            }
            if active {
                covered = Some((id(COVERED)?, candidate(184_500.0, site, &meter)?));
            }
            5_000_000.0
        }
        INTEREST => 1_250_000.0,
        PROFIT if active => 1_250_000.0,
        _ => return Err(invalid("invalid_axis")),
    };
    let seed = input(&req.axis)?.to_f64(&meter).map_err(|_| bad())?;
    if !(req.lower..=upper).contains(&seed) {
        return Err(bad());
    }
    let guards = req
        .guards
        .iter()
        .map(|name| id(name))
        .collect::<Result<_, _>>()?;
    let mut runtime = ExactRuntime::new(graph, status);
    for (&node, value) in inputs {
        meter
            .charge_estimate(value.bits())
            .ok_or_else(|| site.limit())?;
        runtime.inputs.insert(node, value.clone());
    }
    let mut solver = Solver {
        runtime: &runtime,
        outputs: &[output],
        axes: &axes,
        meter: &meter,
        natural: None,
        stats: Stats::default(),
        development: Some(Row { covered, guards }),
        #[cfg(test)]
        visited: HashSet::new(),
        config: Config {
            coordinates: Coordinates::Cents,
            seed,
            lower: Some(req.lower),
            upper: Some(upper),
            target: Amount::F64 {
                bits: format!("{:016x}", req.target.to_bits()),
            },
            tolerance: Amount::Ratio(RatioText {
                n: "1".into(),
                d: "1000000".into(),
            }),
            policy: Policy::Inclusive,
            mode: Mode::Discover,
            max_trials: req.max_trials,
            #[cfg(test)]
            work: graph.limits.eval_work,
        },
    };
    if let Some(x) = req.probe {
        solver.preflight()?;
        if !(req.lower..=upper).contains(&x) || solver.config.coordinates.probe(x) != x {
            return Err(bad());
        }
        let snapshot = solver.trial_runtime(&candidate(x, site, &meter)?)?;
        let mut map = serde_json::Map::new();
        for (node, amount) in snapshot.inputs {
            meter
                .charge_estimate(amount.bits())
                .ok_or_else(|| site.limit())?;
            let name = graph
                .data
                .nodes
                .get(&node)
                .and_then(|n| n.name.as_ref())
                .ok_or_else(bad)?;
            map.insert(name.clone(), json!(amount.wire()));
        }
        return Ok(serde_json::Value::Object(map).to_string());
    }
    let points = match solver.run() {
        Ok(hit) => vec![wire(&hit)],
        Err(Failure::BracketExhausted(pair)) => pair.iter().map(wire).collect(),
        Err(error) => return Err(error),
    };
    Ok(json!({"points":points,"trials":solver.stats.trials,"work":meter.spent()}).to_string())
}

pub(crate) fn run(
    graph: &ExactGraph,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    payload: &str,
) -> Result<String, Box<StructuredError>> {
    search(graph, status, inputs, payload).map_err(|e| {
        Box::new(e.into_structured().unwrap_or_else(|_| {
            StructuredError::new(
                ErrorKind::InternalError,
                ErrorStage::Internal,
                "Unmapped private solve failure.".into(),
            )
        }))
    })
}
