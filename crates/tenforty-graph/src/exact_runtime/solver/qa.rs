use super::{federal::*, *};
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};

const REQUEST_BYTES: usize = 64 * 1024;

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct StateRequest {
    jurisdiction: String,
    #[serde(flatten)]
    inputs: ms_natural::MsInputs,
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    year: u16,
    status: FilingStatus,
    raw: Vec<(String, Amount)>,
    details: Details,
    require: Vec<String>,
    state: Option<StateRequest>,
    routes: Routes,
    /// The selected jurisdiction when it has no manifest form.
    #[serde(default)]
    formless: Option<String>,
    outputs: Vec<String>,
    bounds: Option<[String; 2]>,
    /// With bounds, search outward from this value within them (discovery)
    /// instead of bisecting the bounds themselves.
    #[serde(default)]
    seed: Option<String>,
    /// With a seed: an untrusted candidate input (any binary64, as bits),
    /// tried after the seed and before the search.
    #[serde(default)]
    proposal: Option<String>,
    /// Why there is no proposal, recorded on a failed search's details.
    #[serde(default)]
    proposal_note: Option<String>,
    /// With a seed: "seed" checks only the starting input (so the caller can
    /// skip proposal work when it is accepted); "after_seed" runs the
    /// proposal and the search without checking the start again. Absent, all
    /// three run in order.
    #[serde(default)]
    phase: Option<String>,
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

const LONG_TERM_GAIN: &str = "long_term_capital_gains";
const SPECIAL_GAIN_PARTS: [&str; 2] = ["collectibles_gain", "unrecaptured_section_1250_gain"];

/// Refuse a search domain that reaches amounts the public model refuses.
///
/// collectibles_gain and unrecaptured_section_1250_gain are parts of
/// long_term_capital_gains, and neither may be positive beside a short-term
/// loss. Amounts are read as the model reads them (the canonical shortest
/// decimal of each float); an absent amount is zero.
fn check_special_gain_domain(
    raw: &[(&str, Amount)],
    axis: &str,
    lower: f64,
    upper: f64,
    site: OperationSite<'_>,
    meter: &WorkMeter,
) -> Result<(), Failure> {
    let read = |name: &str| -> Result<Exact, Failure> {
        raw.iter()
            .find(|(raw_name, _)| *raw_name == name)
            .map_or(Ok(Exact::zero()), |(_, amount)| amount.read(site, meter))
    };
    if let Some(other) = SPECIAL_GAIN_PARTS
        .iter()
        .find(|&&part| part != axis)
        .filter(|_| SPECIAL_GAIN_PARTS.contains(&axis))
    {
        if upper > 0.0 {
            let upper = candidate(upper, site, meter)?;
            let loss = read("short_term_capital_gains")?.lt(&Exact::zero(), site)?;
            let room = read(LONG_TERM_GAIN)?.sub(&read(other)?, site)?;
            if loss || room.lt(&upper, site)? {
                return Err(invalid("invalid_config"));
            }
        }
    } else if axis == LONG_TERM_GAIN {
        let special = read(SPECIAL_GAIN_PARTS[0])?.add(&read(SPECIAL_GAIN_PARTS[1])?, site)?;
        if candidate(lower, site, meter)?.lt(&special, site)? {
            return Err(invalid("invalid_config"));
        }
    }
    Ok(())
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

    // A phase belongs only to a seeded search with its domain bounds.
    if request.phase.as_deref().is_some_and(|phase| {
        !matches!(phase, "seed" | "after_seed")
            || request.seed.is_none()
            || request.bounds.is_none()
    }) {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }

    // A row with a manifest form never claims a formless jurisdiction.
    if request.formless.is_some() && request.state.is_some() {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }
    let formless_lines = request
        .formless
        .as_deref()
        .map(|jurisdiction| authenticated_formless_outputs(graph, request.year, jurisdiction))
        .transpose()?
        .unwrap_or_default();
    // Verified input bytes are supplied by Python; graph load has its own cap.
    let form = request
        .state
        .as_ref()
        .map(|state| authenticated_state_form(graph, request.year, &state.jurisdiction))
        .transpose()?;
    let context = form
        .as_ref()
        .zip(request.state.as_ref())
        .map(|(form, state)| ms_natural::MsContext {
            form,
            inputs: &state.inputs,
        });
    let require = if let Some(form) = &form {
        complete_require(form, &request.require)?
    } else if request.require.is_empty() {
        Vec::new()
    } else {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    };
    let loaded;
    let graph = match shipped_graph(graph, request.year)? {
        Some(shipped) => shipped,
        None => {
            loaded = ExactGraph::load(graph, ExactLimits::default()).map_err(Failure::Load)?;
            &loaded
        }
    };
    let meter = WorkMeter::new(graph.limits, request.work.min(graph.limits.eval_work));
    let outputs = request
        .outputs
        .iter()
        .map(|name| lookup(graph, name, None, &meter))
        .collect::<Result<Vec<_>, _>>()
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
    meter
        .charge((request.raw.len() + request.require.len()) as u64)
        .ok_or_else(|| {
            Failure::from(EvalError::ResourceLimit(outputs[0])).at_stage(ErrorStage::Prepare)
        })?;
    let formless_outputs = formless_lines
        .iter()
        .map(|name| lookup(graph, name, None, &meter))
        .collect::<Result<Vec<_>, _>>()
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
    let (names, amounts): (Vec<_>, Vec<_>) = request.raw.into_iter().unzip();
    let raw = names
        .iter()
        .zip(amounts)
        .map(|(name, amount)| (name.as_str(), amount))
        .collect::<Vec<_>>();
    let row = FederalRow {
        graph,
        year: request.year,
        status: request.status,
        raw: &raw,
        details: &request.details,
        require: &require,
        routes: &request.routes,
        ms: context.as_ref(),
        formless_outputs: &formless_outputs,
    };
    let reply = if let Some([lower_bits, upper_bits]) = request.bounds {
        let lower = decode_bits(&lower_bits)?;
        let upper = decode_bits(&upper_bits)?;
        check_special_gain_domain(
            &raw,
            &request.axis,
            lower,
            upper,
            OperationSite {
                node: outputs[0],
                meter: Some(&meter),
            },
            &meter,
        )
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        let (seed, mode, max_trials) = match request.seed.as_deref() {
            // Outward probes double to the domain edge on each side; bisection
            // can then halve down to adjacent floats, through subnormals at zero.
            Some(seed) => (decode_bits(seed)?, Mode::Discover, 2400),
            None => (lower, Mode::Bisection, 100),
        };
        let allowance = request.work.min(graph.limits.eval_work);
        // One exact attempt: a degenerate bracket tries a single input through
        // the same trial and replay as the search; the search itself is the
        // seeded mode. Each attempt has its own meter and trial budget.
        let attempt = |mode, seed: f64, lower: f64, upper: f64, max_trials, meter: &WorkMeter| {
            row.solve_with_meter(
                &outputs,
                &request.axis,
                Config {
                    seed,
                    lower: Some(lower),
                    upper: Some(upper),
                    target: request.target.clone(),
                    tolerance: request.tolerance.clone(),
                    policy: Policy::Inclusive,
                    mode,
                    max_trials,
                    #[cfg(test)]
                    work: request.work,
                },
                meter,
            )
        };
        let mut trials = 0;
        let mut accepted = None;
        let mut note = request.proposal_note.clone();
        let (check_seed, seed_only) = match request.phase.as_deref() {
            None => (true, false),
            Some("seed") => (true, true),
            // "after_seed": any other phase was refused before dispatch.
            Some(_) => (false, false),
        };
        let mut seed_open = true;
        if matches!(mode, Mode::Discover) && check_seed {
            // The starting input first, exactly. A starting input refused
            // outright (not merely off target) goes straight to the search,
            // which tries it again first and reports it as #554 does.
            let start = seed.clamp(lower, upper) + 0.0;
            let first = attempt(
                Mode::Bisection,
                start,
                start,
                start,
                1,
                &WorkMeter::new(graph.limits, allowance),
            );
            trials += first.stats.trials;
            if first.result.is_ok() || replay_mismatch(first.result.as_ref().err()) {
                accepted = Some(first);
            } else {
                seed_open = not_accepted(first.result.as_ref().err());
                if seed_only {
                    if !seed_open {
                        // Refused outright: the search would report this same
                        // failure at its first trial, so report it now.
                        return Err(first.result.err().expect("checked above"));
                    }
                    // Off target: the caller decides whether proposal work is
                    // worth doing.
                    return Ok(
                        serde_json::json!({"seed": "not_accepted", "trials": trials}).to_string(),
                    );
                }
                if !seed_open {
                    note = None;
                }
            }
        }
        if accepted.is_none() && seed_open && matches!(mode, Mode::Discover) {
            if let Some(bits) = request.proposal.as_deref() {
                let proposal = decode_bits(bits)?;
                if !(proposal.is_finite() && proposal >= lower && proposal <= upper) {
                    note = Some("out_of_domain".into());
                } else {
                    let proposal = proposal + 0.0;
                    let tried = attempt(
                        Mode::Bisection,
                        proposal,
                        proposal,
                        proposal,
                        1,
                        &WorkMeter::new(graph.limits, allowance),
                    );
                    trials += tried.stats.trials;
                    if tried.result.is_ok() || replay_mismatch(tried.result.as_ref().err()) {
                        accepted = Some(tried);
                    } else {
                        // Not within tolerance, or refused there (a failed
                        // invariant, a required fact): the search decides.
                        note = Some("not_accepted".into());
                    }
                }
            }
        }
        let search_meter = WorkMeter::new(graph.limits, allowance);
        let outcome = match accepted {
            Some(outcome) => outcome,
            None => {
                let searched = attempt(mode, seed, lower, upper, max_trials, &search_meter);
                trials += searched.stats.trials;
                searched
            }
        };
        let outcome = Outcome {
            result: outcome
                .result
                .map_err(|error| with_proposal_note(error, note.as_deref())),
            ..outcome
        };
        let trial = outcome.result?;
        serde_json::json!({"result": {
            "bits": format!("{:016x}", trial.bits),
            "coordinate": trial.coordinate.wire(), "residual": trial.residual.wire()
        }, "work": outcome.work, "trials": trials,
            "replays": outcome.stats.replays, "work_before_replay": outcome.stats.work_before_replay,
            "work_before_replay_require": outcome.stats.work_before_replay_require.get()})
    } else {
        let point = row.point_with_meter(&outputs, &meter)?;
        meter.charge_estimate(point.bits()).ok_or_else(|| {
            Failure::from(EvalError::ResourceLimit(outputs[0])).at_stage(ErrorStage::Output)
        })?;
        serde_json::json!({"point": point.wire(), "work": meter.spent()})
    };
    Ok(reply.to_string())
}

/// Whether an attempt failed only in its replay: a correctness diagnostic to
/// raise, never a reason to keep searching.
fn replay_mismatch(error: Option<&Failure>) -> bool {
    match error {
        Some(Failure::AtStage(_, inner)) => replay_mismatch(Some(inner)),
        Some(Failure::Invalid(kind, _)) => *kind == "replay_mismatch",
        _ => false,
    }
}

/// Whether a single-input attempt ended only because its input was not
/// within tolerance (a degenerate bracket with no sign change).
fn not_accepted(error: Option<&Failure>) -> bool {
    match error {
        Some(Failure::AtStage(_, inner)) => not_accepted(Some(inner)),
        Some(Failure::Invalid(kind, _)) => *kind == "no_bracket",
        _ => false,
    }
}

/// Record on a failed search how the proposal before it ended.
fn with_proposal_note(error: Failure, note: Option<&str>) -> Failure {
    let Some(note) = note else {
        return error;
    };
    match error.into_structured() {
        Ok(mut record) => {
            record.details.insert("proposal".into(), note.into());
            Failure::Structured(Box::new(record))
        }
        Err(_) => Failure::Structured(Box::new(StructuredError::new(
            ErrorKind::InternalError,
            ErrorStage::Internal,
            "Unmapped private natural solve failure.".into(),
        ))),
    }
}

/// Feature-gated, shipped-MS-only prepared point; not a natural state solver.
#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct MsPreparedRequest {
    year: u16,
    status: FilingStatus,
    inputs: Vec<(String, Amount)>,
    require: Vec<String>,
    outputs: Vec<String>,
    work: u64,
}

pub(crate) fn run_ms_prepared(graph: &str, payload: &str) -> Result<String, Box<StructuredError>> {
    if payload.len() > REQUEST_BYTES || graph.len() > ExactLimits::default().graph_bytes {
        return Err(Box::new(StructuredError::new(
            ErrorKind::ResourceLimit,
            ErrorStage::Prepare,
            "Private state request exceeds its transport limit.".into(),
        )));
    }
    let request: MsPreparedRequest = serde_json::from_str(payload).map_err(|_| {
        Box::new(StructuredError::new(
            ErrorKind::InvalidJson,
            ErrorStage::Prepare,
            "Invalid private state request.".into(),
        ))
    })?;
    ms_prepared(graph, request).map_err(|error| {
        Box::new(error.into_structured().unwrap_or_else(|_| {
            StructuredError::new(
                ErrorKind::InternalError,
                ErrorStage::Internal,
                "Unmapped private state failure.".into(),
            )
        }))
    })
}

use crate::shipped::shipped;

static SHIPPED_GRAPHS: [std::sync::OnceLock<ExactGraph>; 2] =
    [std::sync::OnceLock::new(), std::sync::OnceLock::new()];
static SHIPPED_MANIFESTS: [std::sync::OnceLock<serde_json::Value>; 2] =
    [std::sync::OnceLock::new(), std::sync::OnceLock::new()];

/// The loaded exact graph when `source` is byte-for-byte the graph compiled
/// into this extension for `year`, loaded once per process; None for any
/// other source, which the caller loads itself. The cached graph is the same
/// load of the same bytes, under the same limits.
fn shipped_graph(source: &str, year: u16) -> Result<Option<&'static ExactGraph>, Failure> {
    let Some((slot, expected, _)) = shipped(year) else {
        return Ok(None);
    };
    if source != expected {
        return Ok(None);
    }
    let cell = &SHIPPED_GRAPHS[slot];
    if cell.get().is_none() {
        let graph = ExactGraph::load(expected, ExactLimits::default()).map_err(Failure::Load)?;
        let _ = cell.set(graph);
    }
    Ok(cell.get())
}

/// The manifest that ships with this exact graph, after checking the graph is
/// the shipped one. Parsed once per process.
fn verified_manifest(source: &str, year: u16) -> Result<&'static serde_json::Value, Failure> {
    const MAX_MANIFEST_BYTES: usize = 4 * 1024 * 1024;
    let Some((slot, expected_graph, manifest)) = shipped(year) else {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    };
    if source != expected_graph || manifest.len() > MAX_MANIFEST_BYTES {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }
    let cell = &SHIPPED_MANIFESTS[slot];
    if cell.get().is_none() {
        let declared: serde_json::Value = serde_json::from_str(manifest)
            .map_err(|_| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
        let _ = cell.set(declared);
    }
    Ok(cell.get().expect("set above"))
}

/// The tax lines of a jurisdiction that the verified manifest positively
/// declares levies no individual income tax: exactly one inventoried form
/// with the jurisdiction's lowercase code as prefix, carrying that
/// declaration, and no declared form. Absence of declarations is not enough.
fn authenticated_formless_outputs(
    source: &str,
    year: u16,
    jurisdiction: &str,
) -> Result<Vec<String>, Failure> {
    let invalid = || invalid("invalid_config").at_stage(ErrorStage::Prepare);
    let manifest = verified_manifest(source, year)?;
    if jurisdiction.len() != 2 || !jurisdiction.bytes().all(|byte| byte.is_ascii_uppercase()) {
        return Err(invalid());
    }
    let declared = manifest["forms"].as_array().ok_or_else(invalid)?;
    if declared
        .iter()
        .any(|form| form["jurisdiction"] == jurisdiction)
    {
        return Err(invalid());
    }
    let prefix = format!("{}_", jurisdiction.to_ascii_lowercase());
    let mut entries = manifest["inventory"]
        .as_array()
        .ok_or_else(invalid)?
        .iter()
        .filter(|entry| {
            entry["form"]
                .as_str()
                .is_some_and(|form| form.starts_with(&prefix))
        });
    let (Some(entry), None) = (entries.next(), entries.next()) else {
        return Err(invalid());
    };
    let form = entry["form"].as_str().ok_or_else(invalid)?;
    let lines = entry["no_individual_income_tax"]
        .as_array()
        .filter(|lines| !lines.is_empty())
        .ok_or_else(invalid)?;
    lines
        .iter()
        .map(|line| {
            line["node"]
                .as_str()
                .filter(|node| {
                    node.strip_prefix(form)
                        .is_some_and(|rest| rest.starts_with('_'))
                })
                .map(str::to_owned)
                .ok_or_else(invalid)
        })
        .collect()
}

pub(crate) fn authenticated_ms_form(source: &str, year: u16) -> Result<serde_json::Value, Failure> {
    let form = authenticated_state_form(source, year, "MS")?;
    if form["invariants"].as_array().is_none_or(Vec::is_empty) {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }
    Ok(form)
}

/// The verified manifest's declarations for one jurisdiction, with the
/// manifest's concept-to-field map and the form's node prefix attached.
pub(crate) fn authenticated_state_form(
    source: &str,
    year: u16,
    jurisdiction: &str,
) -> Result<serde_json::Value, Failure> {
    let declared = verified_manifest(source, year)?;
    let form = declared["forms"]
        .as_array()
        .and_then(|forms| {
            forms
                .iter()
                .find(|form| form["jurisdiction"] == jurisdiction)
        })
        .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
    if form["invariants"].as_array().is_none() {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }
    let concepts = declared["concepts"]
        .as_array()
        .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
    let mut fields = serde_json::Map::new();
    for concept in concepts {
        let (Some(id), Some(field)) = (concept["id"].as_str(), concept["field"].as_str()) else {
            return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
        };
        fields.insert(id.to_owned(), field.into());
    }
    let prefix = form["form"]
        .as_str()
        .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
    let mut form = form.clone();
    form["concept_fields"] = fields.into();
    form["node_prefix"] = format!("{prefix}_").into();
    Ok(form)
}

fn complete_require<'a>(
    form: &'a serde_json::Value,
    supplied: &[String],
) -> Result<Vec<&'a str>, Failure> {
    let invalid = || invalid("invalid_config").at_stage(ErrorStage::Prepare);
    let rules = form["invariants"].as_array().ok_or_else(invalid)?;
    let ordered = rules
        .iter()
        .map(|rule| rule["id"].as_str())
        .collect::<Option<Vec<_>>>()
        .ok_or_else(invalid)?;
    let expected: HashSet<_> = ordered.iter().copied().collect();
    let supplied_set: HashSet<_> = supplied.iter().map(String::as_str).collect();
    if expected.len() != ordered.len()
        || supplied_set.len() != supplied.len()
        || expected != supplied_set
    {
        return Err(invalid());
    }
    Ok(ordered)
}

fn ms_prepared(source: &str, request: MsPreparedRequest) -> Result<String, Failure> {
    let form = authenticated_ms_form(source, request.year)?;
    let require = complete_require(&form, &request.require)?;
    if request.inputs.len() > 32
        || request.outputs.len() != 1
        || !matches!(
            request.outputs[0].as_str(),
            "ms_80105_L17_ms_computed_tax" | "us_1040_L1a_wages"
        )
    {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }
    let facts = form["facts"]
        .as_array()
        .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
    let mut allowed_inputs = HashSet::from(["us_1040_L1a_wages"]);
    for fact in facts {
        if fact["kind"] == "state"
            || (fact["kind"] == "bound"
                && matches!(fact["concept"].as_str(), Some("wages" | "dependent-count")))
        {
            allowed_inputs.insert(
                fact["node"]
                    .as_str()
                    .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?,
            );
        }
    }
    if request
        .inputs
        .iter()
        .any(|(name, _)| !allowed_inputs.contains(name.as_str()))
    {
        return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
    }
    let loaded;
    let graph = match shipped_graph(source, request.year)? {
        Some(shipped) => shipped,
        None => {
            loaded = ExactGraph::load(source, ExactLimits::default()).map_err(Failure::Load)?;
            &loaded
        }
    };
    let meter = WorkMeter::new(graph.limits, request.work.min(graph.limits.eval_work));
    let output = lookup(graph, &request.outputs[0], None, &meter)
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
    let mut snapshot = ExactRuntime::new(graph, request.status);
    let mut seen = HashSet::new();
    for (name, amount) in request.inputs {
        let node = lookup(graph, &name, Some(output), &meter)
            .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        if !seen.insert(node) {
            return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
        }
        let value = amount
            .read(
                OperationSite {
                    node,
                    meter: Some(&meter),
                },
                &meter,
            )
            .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        graph
            .data
            .validate_set(node, &value)
            .map_err(|error| Failure::from(error).at_stage(ErrorStage::Prepare))?;
        snapshot.inputs.insert(node, value);
    }
    // Required presence is separate from guarded Require predicates: a missing
    // column must not disable a `when_present` consistency check.
    let state_facts = form["facts"]
        .as_array()
        .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
    for fact in state_facts.iter().filter(|fact| fact["kind"] == "state") {
        let name = fact["node"]
            .as_str()
            .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?;
        let node = lookup(graph, name, Some(output), &meter)
            .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        let op = &graph
            .data
            .nodes
            .get(&node)
            .ok_or_else(|| invalid("invalid_config").at_stage(ErrorStage::Prepare))?
            .op;
        let crate::graph::Op::Fact { spec } = op else {
            return Err(invalid("invalid_config").at_stage(ErrorStage::Prepare));
        };
        let required = spec.policies.iter().any(|policy| {
            policy.status == request.status
                && matches!(policy.absence, crate::fact::Absence::Required)
        });
        if required && !snapshot.inputs.contains_key(&node) {
            return Err(Failure::from(EvalError::RequiredFact(name.to_owned()))
                .at_stage(ErrorStage::Prepare));
        }
    }
    let work_before_require = meter.spent();
    let result = evaluate_prepared(snapshot, &[output], &require, &[], &meter)?;
    let work_before_projection = meter.spent();
    meter.charge_estimate(result.bits()).ok_or_else(|| {
        Failure::from(EvalError::ResourceLimit(output)).at_stage(ErrorStage::Output)
    })?;
    Ok(serde_json::json!({"values": [result.wire()], "work": meter.spent(), "work_before_require": work_before_require, "work_before_projection": work_before_projection}).to_string())
}
