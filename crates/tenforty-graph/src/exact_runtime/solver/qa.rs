use super::{federal::*, *};
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};

const REQUEST_BYTES: usize = 64 * 1024;

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    year: u16,
    status: FilingStatus,
    raw: Vec<(String, Amount)>,
    details: Details,
    require: Vec<String>,
    routes: Routes,
    outputs: Vec<String>,
    bounds: Option<[String; 2]>,
    axis: String,
    target: Amount,
    tolerance: Amount,
    work: u64,
}

pub(crate) fn run_federal(graph: &str, payload: &str) -> Result<String, Box<StructuredError>> {
    if payload.len() > REQUEST_BYTES {
        return Err(Box::new(StructuredError::new(
            ErrorKind::ResourceLimit,
            ErrorStage::Prepare,
            "Private natural solve request exceeds its transport limit.".into(),
        )));
    }
    let request: Request = serde_json::from_str(payload).map_err(|_| {
        Box::new(StructuredError::new(
            ErrorKind::InvalidJson,
            ErrorStage::Prepare,
            "Invalid private natural solve request.".into(),
        ))
    })?;
    run(graph, request).map_err(|error| {
        Box::new(error.into_structured().unwrap_or_else(|_| {
            StructuredError::new(
                ErrorKind::InternalError,
                ErrorStage::Internal,
                "Unmapped private natural solve failure.".into(),
            )
        }))
    })
}

fn run(graph: &str, request: Request) -> Result<String, Failure> {
    if request.raw.len() > 32
        || request.routes.len() > 32
        || request.require.len() > 32
        || !(1..=16).contains(&request.outputs.len())
        || request.routes.values().any(|list| list.len() > 8)
        || request
            .outputs
            .iter()
            .chain(&request.require)
            .any(|name| name.len() > 128)
        || request.routes.iter().any(|(name, targets)| {
            name.len() > 64 || targets.iter().any(|target| target.len() > 128)
        })
    {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }

    // Verified input bytes are supplied by Python; graph load has its own cap.
    let graph = ExactGraph::load(graph, ExactLimits::default()).map_err(Failure::Load)?;
    let meter = WorkMeter::new(graph.limits, request.work.min(graph.limits.eval_work));
    let outputs = request
        .outputs
        .iter()
        .map(|name| lookup(&graph, name, None, &meter))
        .collect::<Result<Vec<_>, _>>()
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
    meter
        .charge((request.raw.len() + request.require.len()) as u64)
        .ok_or_else(|| {
            Failure::from(EvalError::ResourceLimit(outputs[0])).at_stage(ErrorStage::Prepare)
        })?;
    let (names, amounts): (Vec<_>, Vec<_>) = request.raw.into_iter().unzip();
    let raw = names
        .iter()
        .zip(amounts)
        .map(|(name, amount)| (name.as_str(), amount))
        .collect::<Vec<_>>();
    let require = request
        .require
        .iter()
        .map(String::as_str)
        .collect::<Vec<_>>();
    let row = FederalRow {
        graph: &graph,
        year: request.year,
        status: request.status,
        raw: &raw,
        details: &request.details,
        require: &require,
        routes: &request.routes,
    };
    let reply = if let Some([lower_bits, upper_bits]) = request.bounds {
        let lower = decode_bits(&lower_bits)?;
        let upper = decode_bits(&upper_bits)?;
        let outcome = row.solve_with_meter(
            &outputs,
            &request.axis,
            Config {
                seed: lower,
                lower: Some(lower),
                upper: Some(upper),
                target: request.target,
                tolerance: request.tolerance,
                policy: Policy::Inclusive,
                mode: Mode::Bisection,
                max_trials: 100,
                #[cfg(test)]
                work: request.work,
            },
            &meter,
        );
        let trial = outcome.result?;
        serde_json::json!({"result": {
            "bits": format!("{:016x}", trial.bits),
            "coordinate": trial.coordinate.wire(), "residual": trial.residual.wire()
        }, "work": outcome.work, "trials": outcome.stats.trials,
            "replays": outcome.stats.replays, "work_before_replay": outcome.stats.work_before_replay})
    } else {
        let point = row.point_with_meter(&outputs, &meter)?;
        meter.charge_estimate(point.bits()).ok_or_else(|| {
            Failure::from(EvalError::ResourceLimit(outputs[0])).at_stage(ErrorStage::Output)
        })?;
        serde_json::json!({"point": point.wire(), "work": meter.spent()})
    };
    Ok(reply.to_string())
}
