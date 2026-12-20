use super::*;
use crate::exact::RatioText;
use crate::exact_limits::OperationSite;
use crate::operation_math::Scalar;
#[cfg(test)]
use crate::operations::{certified::DirectionError, Mode as DirectionalMode};
#[cfg(test)]
use directional::QueryError;
use std::cmp::Ordering;
use std::collections::HashSet;

mod federal;
mod ms_natural;
mod natural;
#[cfg(test)]
mod natural_direction;
#[cfg(test)]
mod protocol;
#[cfg(feature = "python")]
mod qa;
mod state_recipe;
#[cfg(feature = "python")]
pub(crate) use qa::{run_federal, run_ms_prepared};

#[derive(Clone, Copy, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum Policy {
    Strict,
    Inclusive,
}

#[derive(Clone, Copy, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum Mode {
    #[cfg(test)]
    Newton,
    Bisection,
    /// Search outward from the seed, within the configured domain, for two
    /// probes whose residuals have opposite signs, then bisect between them.
    Discover,
}

#[derive(serde::Deserialize)]
#[serde(untagged)]
enum Amount {
    Ratio(RatioText),
    F64 { bits: String },
}

struct Config {
    seed: f64,
    lower: Option<f64>,
    upper: Option<f64>,
    target: Amount,
    tolerance: Amount,
    policy: Policy,
    mode: Mode,
    max_trials: u32,
    #[cfg(test)]
    work: u64,
}

#[derive(Clone)]
struct Trial {
    bits: u64,
    coordinate: Exact,
    residual: Exact,
    sign: Ordering,
    accepted: bool,
}

impl Trial {
    fn candidate(&self) -> f64 {
        f64::from_bits(self.bits)
    }
}

enum Failure {
    AtStage(crate::structured_error::ErrorStage, Box<Failure>),
    Structured(Box<crate::structured_error::StructuredError>),
    Load(crate::exact_graph::LoadError),
    Invalid(&'static str, Option<NodeId>),
    Eval(EvalError),
    #[cfg(test)]
    Direction(DirectionError),
    BracketExhausted(Box<[Trial; 2]>),
}

impl Failure {
    fn at_stage(self, stage: crate::structured_error::ErrorStage) -> Self {
        match self {
            Self::AtStage(..) => self,
            _ => Self::AtStage(stage, Box::new(self)),
        }
    }

    fn override_stage(self, stage: crate::structured_error::ErrorStage) -> Self {
        Self::AtStage(stage, Box::new(self))
    }

    fn into_structured(self) -> Result<crate::structured_error::StructuredError, &'static str> {
        use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
        match self {
            Self::AtStage(stage, source) => {
                let mut record = source.into_structured()?;
                if stage == ErrorStage::Replay || record.stage != ErrorStage::Invariant {
                    record.stage = stage;
                }
                Ok(record)
            }
            Self::Structured(record) => Ok(*record),
            Self::Load(error) => StructuredError::from_load(error).map_err(|error| error.0),
            Self::Invalid(kind, node) => {
                let kind = ErrorKind::from_code(kind).ok_or(kind)?;
                let mut record = StructuredError::new(
                    kind,
                    ErrorStage::Solve,
                    invalid_message(kind.code()).into(),
                );
                record.node = node;
                Ok(record)
            }
            Self::Eval(error) => Ok(StructuredError::from_eval(ErrorStage::Solve, error)),
            #[cfg(test)]
            Self::Direction(error) => Ok(StructuredError::from_direction(error)),
            Self::BracketExhausted(endpoints) => {
                let mut record = StructuredError::new(
                    ErrorKind::BracketExhausted,
                    ErrorStage::Solve,
                    "No acceptable value exists in the local bracket.".into(),
                );
                let endpoints: Vec<_> = endpoints.iter().map(|trial| serde_json::json!({
                    "bits": format!("{:016x}", trial.bits), "coordinate": trial.coordinate.wire(), "residual": trial.residual.wire(),
                })).collect();
                record
                    .details
                    .insert("endpoints".into(), serde_json::json!(endpoints));
                Ok(record)
            }
        }
    }
}

/// A readable message for a solver refusal that carries no details of its own.
fn invalid_message(code: &str) -> &'static str {
    match code {
        "invalid_axis" => "The solve axis is not an amount this return can vary.",
        "duplicate_axis" => "The solve names the same axis twice.",
        "unknown_input" => "The solve names an input this return does not have.",
        "invalid_scalar" => "An amount is outside the range its line accepts.",
        "nonfinite_input" => "An amount is not a finite number.",
        "node_not_found" => "The solve names a line this return does not have.",
        "resource_limit" => "The solve exceeded its work allowance.",
        "iteration_limit" => "The solve used its trial budget without accepting an input.",
        "no_bracket" => "The probes found no input on the other side of the target.",
        "no_progress" => "The solve stopped without accepting an input.",
        "replay_mismatch" => "The fresh replay of the accepted input did not accept it.",
        _ => "The solve could not be prepared for this return.",
    }
}

impl From<EvalError> for Failure {
    fn from(error: EvalError) -> Self {
        Self::Eval(error)
    }
}

#[derive(Default)]
struct Stats {
    trials: u32,
    replays: u32,
    work_before_replay: Option<u64>,
    work_before_replay_require: std::cell::Cell<Option<u64>>,
}

struct Outcome {
    result: Result<Trial, Failure>,
    stats: Stats,
    work: u64,
}

struct Solver<'a, 'g> {
    runtime: &'a ExactRuntime<'g>,
    outputs: &'a [NodeId],
    axes: &'a [NodeId],
    config: Config,
    meter: &'a WorkMeter,
    stats: Stats,
    #[cfg(test)]
    visited: HashSet<u64>,
    natural: Option<&'a natural::NaturalRow<'a>>,
}

struct Problem {
    target: Exact,
    tolerance: Exact,
    lower: Option<Exact>,
    upper: Option<Exact>,
}

#[cfg(test)]
fn solve(
    runtime: &ExactRuntime<'_>,
    outputs: &[NodeId],
    axes: &[NodeId],
    config: Config,
) -> Outcome {
    solve_with_row(runtime, outputs, axes, config, None)
}

#[cfg(test)]
fn solve_with_row(
    runtime: &ExactRuntime<'_>,
    outputs: &[NodeId],
    axes: &[NodeId],
    config: Config,
    natural: Option<&natural::NaturalRow<'_>>,
) -> Outcome {
    let meter = WorkMeter::new(runtime.limits, config.work.min(runtime.limits.eval_work));
    solve_with_meter(runtime, outputs, axes, config, natural, &meter)
}

fn solve_with_meter(
    runtime: &ExactRuntime<'_>,
    outputs: &[NodeId],
    axes: &[NodeId],
    config: Config,
    natural: Option<&natural::NaturalRow<'_>>,
    meter: &WorkMeter,
) -> Outcome {
    let mut solver = Solver {
        runtime,
        outputs,
        axes,
        config,
        meter,
        stats: Stats::default(),
        #[cfg(test)]
        visited: HashSet::new(),
        natural,
    };
    let result = solver.run();
    Outcome {
        result,
        stats: solver.stats,
        work: solver.meter.spent(),
    }
}

fn invalid(kind: &'static str) -> Failure {
    Failure::Invalid(kind, None)
}

fn decode_bits(bits: &str) -> Result<f64, Failure> {
    if bits.len() != 16 || !bits.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        return Err(invalid("invalid_config"));
    }
    u64::from_str_radix(bits, 16)
        .map(f64::from_bits)
        .map_err(|_| invalid("invalid_config"))
}

fn candidate(value: f64, site: OperationSite<'_>, meter: &WorkMeter) -> Result<Exact, Failure> {
    // Charge inspection and decimal extraction even for zero and malformed inputs.
    meter.charge(1).ok_or_else(|| site.limit())?;
    convert_f64(value, meter).map_err(|kind| {
        if kind == "resource_limit" {
            Failure::Eval(site.limit())
        } else {
            Failure::Invalid(kind, Some(site.node))
        }
    })
}

impl Amount {
    fn read(&self, site: OperationSite<'_>, meter: &WorkMeter) -> Result<Exact, Failure> {
        match self {
            Self::F64 { bits } => candidate(decode_bits(bits)?, site, meter),
            Self::Ratio(ratio) => Exact::from_ratio(ratio, meter).map_err(|error| match error {
                NumberError::Limit => Failure::Eval(site.limit()),
                NumberError::Invalid => Failure::Invalid("invalid_scalar", Some(site.node)),
            }),
        }
    }
}

impl Solver<'_, '_> {
    fn site(&self, node: NodeId) -> OperationSite<'_> {
        OperationSite {
            node,
            meter: Some(self.meter),
        }
    }

    fn preflight(&self) -> Result<Problem, Failure> {
        if self.outputs.is_empty() || self.axes.is_empty() || self.config.max_trials == 0 {
            return Err(invalid("invalid_config"));
        }
        let graph = &self.runtime.graph.data;
        validate_outputs(self.runtime.graph, self.outputs, self.meter)?;
        let mut seen = HashSet::new();
        for &id in self.axes {
            self.meter.charge(1).ok_or_else(|| self.site(id).limit())?;
            let op = graph.nodes.get(&id).map(|node| &node.op);
            if !matches!(op, Some(Op::Input))
                && !matches!(op, Some(Op::Fact { spec }) if !spec.discrete())
            {
                return Err(Failure::Invalid("invalid_axis", Some(id)));
            }
            if !seen.insert(id) {
                return Err(Failure::Invalid("duplicate_axis", Some(id)));
            }
        }

        if let Some(row) = self.natural {
            if !matches!(self.config.mode, Mode::Bisection | Mode::Discover)
                || !matches!(self.config.policy, Policy::Inclusive)
                || self.axes.len() != 1
            {
                return Err(invalid("invalid_config"));
            }
            row.validate(Some(self.axes[0]), self.meter)
                .map_err(|error| error.at_stage(crate::structured_error::ErrorStage::Prepare))?;
        }

        let site = self.site(self.outputs[0]);
        let target = self.config.target.read(site, self.meter)?;
        let tolerance = self.config.tolerance.read(site, self.meter)?;
        if tolerance.lt(&Exact::zero(), site)? {
            return Err(invalid("invalid_config"));
        }
        let normalize = |value| candidate(value, site, self.meter);
        let lower = self.config.lower.map(normalize).transpose()?;
        let upper = self.config.upper.map(normalize).transpose()?;
        if let (Some(lower), Some(upper)) = (&lower, &upper) {
            if lower.gt(upper, site)? {
                return Err(invalid("invalid_config"));
            }
        }
        if matches!(self.config.mode, Mode::Bisection | Mode::Discover)
            && (lower.is_none() || upper.is_none())
        {
            return Err(invalid("invalid_config"));
        }
        let problem = Problem {
            target,
            tolerance,
            lower,
            upper,
        };
        if !self.config.seed.is_finite() {
            return Err(Failure::Invalid("nonfinite_input", Some(site.node)));
        }
        Ok(problem)
    }

    fn trial_runtime(&self, coordinate: &Exact) -> Result<ExactRuntime<'_>, Failure> {
        if let Some(row) = self.natural {
            return row.prepare(Some((self.axes[0], coordinate)), self.meter);
        }
        // Charge every clone before allocating a trial snapshot.
        for (&id, value) in &self.runtime.inputs {
            self.meter
                .charge_estimate(value.bits())
                .ok_or_else(|| self.site(id).limit())?;
        }
        for &id in self.axes {
            self.meter
                .charge_estimate(coordinate.bits())
                .ok_or_else(|| self.site(id).limit())?;
            let graph = &self.runtime.graph.data;
            if graph.has_fact_schema() {
                self.meter.charge(1).ok_or_else(|| self.site(id).limit())?;
                graph.validate_set(id, coordinate)?;
            }
        }
        Ok(ExactRuntime {
            graph: self.runtime.graph,
            status: self.runtime.status,
            limits: self.runtime.limits,
            inputs: self
                .runtime
                .inputs
                .iter()
                .map(|(&id, value)| (id, value.clone()))
                .chain(self.axes.iter().map(|&id| (id, coordinate.clone())))
                .collect(),
        })
    }

    fn evaluate(&self, value: f64, problem: &Problem) -> Result<Trial, Failure> {
        use crate::structured_error::ErrorStage;
        let site = self.site(self.outputs[0]);
        let (coordinate, snapshot) = (|| -> Result<_, Failure> {
            let coordinate = candidate(value, site, self.meter)?;
            if let Some(lower) = &problem.lower {
                if coordinate.lt(lower, site)? {
                    return Err(invalid("invalid_config"));
                }
            }
            if let Some(upper) = &problem.upper {
                if coordinate.gt(upper, site)? {
                    return Err(invalid("invalid_config"));
                }
            }
            let snapshot = self.trial_runtime(&coordinate)?;
            Ok((coordinate, snapshot))
        })()
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        (|| -> Result<Trial, Failure> {
            let require = self.natural.map_or(&[][..], |row| row.require);
            if self.stats.replays != 0 && self.natural.is_some_and(|row| row.state.is_some()) {
                self.stats
                    .work_before_replay_require
                    .set(Some(self.meter.spent()));
            }
            let conditional = self
                .natural
                .and_then(|row| row.state)
                .map_or(&[][..], |state| state.conditional.as_slice());
            let sum = evaluate_prepared(snapshot, self.outputs, require, conditional, self.meter)?;
            let residual = sum.sub(&problem.target, site)?;
            let sign = residual
                .compare(&Exact::zero(), site)?
                .expect("exact numbers are ordered");
            let magnitude;
            let absolute = if sign.is_lt() {
                magnitude = residual.neg(site)?;
                &magnitude
            } else {
                &residual
            };
            let comparison = absolute
                .compare(&problem.tolerance, site)?
                .expect("exact numbers are ordered");
            let accepted = match self.config.policy {
                Policy::Strict => comparison.is_lt(),
                Policy::Inclusive => comparison.is_le(),
            };
            Ok(Trial {
                bits: value.to_bits(),
                coordinate,
                residual,
                sign,
                accepted,
            })
        })()
        .map_err(|error| error.at_stage(ErrorStage::Point))
    }

    fn trial(&mut self, value: f64, problem: &Problem) -> Result<Trial, Failure> {
        if self.stats.trials >= self.config.max_trials {
            return Err(invalid("iteration_limit"));
        }
        self.stats.trials += 1;
        self.evaluate(value, problem)
    }

    fn replay(&mut self, trial: Trial, problem: &Problem) -> Result<Trial, Failure> {
        use crate::structured_error::ErrorStage;
        self.stats.work_before_replay = Some(self.meter.spent());
        self.stats.replays = 1;
        (|| -> Result<Trial, Failure> {
            let replay = self.evaluate(trial.candidate(), problem)?;
            if !replay.accepted {
                return Err(invalid("replay_mismatch"));
            }
            // Reserve output copying/serialization work before returning it.
            self.meter
                .charge_estimate(replay.coordinate.bits())
                .ok_or_else(|| self.site(self.outputs[0]).limit())?;
            self.meter
                .charge_estimate(replay.residual.bits())
                .ok_or_else(|| self.site(self.outputs[0]).limit())?;
            Ok(replay)
        })()
        .map_err(|error| error.override_stage(ErrorStage::Replay))
    }

    #[cfg(test)]
    fn newton_proposal(&self, trial: &Trial) -> Result<Option<f64>, Failure> {
        use crate::structured_error::ErrorStage;
        self.newton_proposal_inner(trial)
            .map_err(|error| error.at_stage(ErrorStage::Directional))
    }

    #[cfg(test)]
    fn newton_proposal_inner(&self, trial: &Trial) -> Result<Option<f64>, Failure> {
        use crate::structured_error::ErrorStage;
        let snapshot = self
            .trial_runtime(&trial.coordinate)
            .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        // Directional traversal owns a second snapshot copy.
        for (&id, value) in &snapshot.inputs {
            self.meter.charge_estimate(value.bits()).ok_or_else(|| {
                Failure::from(self.site(id).limit()).at_stage(ErrorStage::Prepare)
            })?;
        }
        let reply = directional::query_batch_with_meter(
            &snapshot,
            self.outputs,
            &[self.axes],
            DirectionalMode::Planning,
            false,
            true,
            self.meter,
        );
        let results = match reply.result {
            Ok(results) => results,
            Err(QueryError::ShapeResourceLimit) => {
                return Err(self.site(self.outputs[0]).limit().into())
            }
            Err(QueryError::Point(error)) => {
                return Err(Failure::from(error).at_stage(ErrorStage::Point))
            }
            Err(QueryError::Direction(
                DirectionError::UnresolvedSide { .. } | DirectionError::UnresolvedLimit { .. },
            )) => return Ok(None),
            Err(QueryError::Direction(error)) => return Err(Failure::Direction(error)),
        };
        let [group] = results.as_slice() else {
            unreachable!("one requested axis group");
        };
        assert_eq!(group.len(), self.outputs.len());
        let mut slope = Exact::zero();
        for (&output, cell) in self.outputs.iter().zip(group) {
            let Some(tangent) = &cell.tangent else {
                return Ok(None);
            };
            slope = slope.add(tangent, self.site(output))?;
        }
        let site = self.site(self.outputs[0]);
        if slope.eqv(&Exact::zero(), site)? {
            return Ok(None);
        }
        let delta = trial.residual.quotient(&slope, site)?;
        let delta = match delta.to_f64(self.meter) {
            Ok(delta) => delta,
            Err("float_overflow") => return Ok(None),
            Err(_) => return Err(site.limit().into()),
        };
        let mut next = trial.candidate() - delta;
        if !next.is_finite() {
            return Ok(None);
        }
        if let Some(lower) = self.config.lower {
            next = next.max(lower);
        }
        if let Some(upper) = self.config.upper {
            next = next.min(upper);
        }
        Ok(Some(next))
    }

    fn run(&mut self) -> Result<Trial, Failure> {
        let problem = self.preflight()?;
        #[cfg(test)]
        if matches!(self.config.mode, Mode::Newton) {
            return self.newton(&problem);
        }
        if matches!(self.config.mode, Mode::Discover) {
            return self.discover(&problem);
        }
        self.configured_bracket(&problem, "no_bracket")
    }

    /// Probe outward from the seed in both directions, clamped to the domain,
    /// the side the residual points to first. Each side starts one dollar out
    /// and at least doubles its distance per round: eightfold across a flat
    /// stretch, and where its residual has moved toward the target, to 1.25
    /// times the secant estimate of the crossing from the seed (at most 1024
    /// times its last distance). Two consecutive probes on one side with opposite residual
    /// signs form a bracket, which is narrowed. The probes are local evidence
    /// only: running out of domain on both sides is `no_bracket`, not a claim
    /// that the target is unattainable between probes.
    fn discover(&mut self, problem: &Problem) -> Result<Trial, Failure> {
        let (Some(lower), Some(upper)) = (self.config.lower, self.config.upper) else {
            return Err(invalid("invalid_config"));
        };
        // Signed zeros share a coordinate; probe from +0.
        let seed = self.config.seed.clamp(lower, upper) + 0.0;
        let origin = self.trial(seed, problem)?;
        if origin.accepted {
            return self.replay(origin, problem);
        }
        let toward = if origin.sign.is_gt() { -1.0 } else { 1.0 };
        let mut sides = [
            (toward, 1.0_f64, Some(origin.clone())),
            (-toward, 1.0_f64, Some(origin.clone())),
        ];
        loop {
            self.meter
                .charge(1)
                .ok_or_else(|| self.site(self.outputs[0]).limit())?;
            let mut open = false;
            for (direction, step, previous) in &mut sides {
                let Some(prior) = previous.take() else {
                    continue;
                };
                let value = (seed + *direction * *step).clamp(lower, upper) + 0.0;
                if value == prior.candidate() {
                    // A step below the seed's float spacing moves nothing yet;
                    // only the domain edge closes a side.
                    let edge = if *direction < 0.0 { lower } else { upper };
                    if value != edge {
                        *previous = Some(prior);
                        *step *= 2.0;
                        open = true;
                    }
                    continue;
                }
                let trial = self.trial(value, problem)?;
                if trial.accepted {
                    return self.replay(trial, problem);
                }
                if opposite(&prior, &trial) {
                    return self.bisect(prior, trial, problem);
                }
                *step = self.reach(&origin, &prior, &trial, *step)?;
                *previous = Some(trial);
                open = true;
            }
            if !open {
                return Err(invalid("no_bracket"));
            }
        }
    }

    /// The next outward distance after a probe at `step` with the same
    /// residual sign as the seed: eight times it where the output did not
    /// move since the previous probe on this side (a flat stretch), 1.25
    /// times the secant estimate of the crossing where the residual moved
    /// toward the target (between double and 1024 times the step), and
    /// double it otherwise.
    fn reach(
        &self,
        origin: &Trial,
        prior: &Trial,
        probe: &Trial,
        step: f64,
    ) -> Result<f64, Failure> {
        let site = self.site(self.outputs[0]);
        let doubled = step * 2.0;
        if probe.residual.eqv(&prior.residual, site)? {
            return Ok(step * 8.0);
        }
        let toward = probe
            .residual
            .compare(&origin.residual, site)?
            .is_some_and(|order| order == origin.sign.reverse());
        if !toward {
            return Ok(doubled);
        }
        let drop = origin.residual.sub(&probe.residual, site)?;
        let ratio = origin.residual.quotient(&drop, site)?;
        let Ok(ratio) = ratio.to_f64(self.meter) else {
            return Ok(doubled);
        };
        let estimate = 1.25 * step * ratio;
        Ok(if estimate.is_finite() {
            estimate.clamp(doubled, step * 1024.0)
        } else {
            doubled
        })
    }

    #[cfg(test)]
    fn newton(&mut self, problem: &Problem) -> Result<Trial, Failure> {
        let mut value = self.config.seed;
        let mut previous: Option<Trial> = None;
        loop {
            self.meter
                .charge(1)
                .ok_or_else(|| self.site(self.outputs[0]).limit())?;
            // Shortest round-trip coordinates are injective for nonzero finite
            // binary64. The two signed zeros share a coordinate.
            let identity = if value == 0.0 { 0 } else { value.to_bits() };
            if !self.visited.insert(identity) {
                return self.configured_bracket(problem, "no_progress");
            }

            let trial = self.trial(value, problem)?;
            if trial.accepted {
                return self.replay(trial, problem);
            }
            if let Some(prior) = previous {
                if opposite(&prior, &trial) {
                    return self.bisect(prior, trial, problem);
                }
            }
            let Some(proposal) = self.newton_proposal(&trial)? else {
                return self.configured_bracket(problem, "no_progress");
            };
            previous = Some(trial);
            value = proposal;
        }
    }

    fn configured_bracket(
        &mut self,
        problem: &Problem,
        error: &'static str,
    ) -> Result<Trial, Failure> {
        let (Some(lower), Some(upper)) = (self.config.lower, self.config.upper) else {
            return Err(invalid(error));
        };
        let low = self.trial(lower, problem)?;
        if low.accepted {
            return self.replay(low, problem);
        }
        if low.candidate() == upper {
            return Err(invalid(error));
        }
        let high = self.trial(upper, problem)?;
        if high.accepted {
            return self.replay(high, problem);
        }
        if !opposite(&low, &high) {
            return Err(invalid("no_bracket"));
        }
        self.bisect(low, high, problem)
    }

    /// Narrow an opposite-sign bracket to an accepted input or to two adjacent
    /// floats. In discovery mode each step proposes an Illinois (weighted
    /// false-position) point from the exact residuals, and takes the midpoint instead whenever the
    /// proposal is not strictly inside the bracket, the last step landed on
    /// the same output as the endpoint it replaced (a plateau), or the last
    /// three interpolation steps did not together halve it. Acceptance, the adjacency
    /// stop and the progress check are those of plain bisection.
    fn bisect(
        &mut self,
        mut low: Trial,
        mut high: Trial,
        problem: &Problem,
    ) -> Result<Trial, Failure> {
        if low
            .coordinate
            .gt(&high.coordinate, self.site(self.outputs[0]))?
        {
            std::mem::swap(&mut low, &mut high);
        }
        // Illinois weights on each endpoint's residual, halved each time the
        // same endpoint is kept twice in a row.
        let mut weights = (Exact::one(), Exact::one());
        let mut kept: Option<bool> = None;
        // Bracket widths before each of the interpolation steps since the
        // last midpoint step.
        let mut widths: Vec<f64> = Vec::new();
        // The last step landed on the same output as the endpoint it
        // replaced: a plateau, where interpolation carries no information.
        let mut flat = false;
        loop {
            self.meter
                .charge(1)
                .ok_or_else(|| self.site(self.outputs[0]).limit())?;
            let lower = low.candidate();
            let upper = high.candidate();
            let adjacent = lower.next_up();
            if adjacent >= upper {
                for endpoint in [&low, &high] {
                    for value in [&endpoint.coordinate, &endpoint.residual] {
                        self.meter
                            .charge_estimate(value.bits())
                            .ok_or_else(|| self.site(self.outputs[0]).limit())?;
                    }
                }
                return Err(Failure::BracketExhausted(Box::new([low, high])));
            }
            let midpoint = lower.midpoint(upper);
            let midpoint = if midpoint > lower && midpoint < upper {
                midpoint
            } else {
                adjacent
            };
            // Three interpolation steps that did not halve the bracket between
            // them yield to a midpoint step.
            let force_midpoint =
                flat || (widths.len() >= 3 && upper - lower > widths[widths.len() - 3] / 2.0);
            // The configured-bracket mode (the QA transport) keeps plain
            // bisection; discovery interpolates.
            let interpolated = if force_midpoint || !matches!(self.config.mode, Mode::Discover) {
                None
            } else {
                self.illinois(&low, &high, &weights)?
                    .filter(|value| *value > lower && *value < upper)
            };
            let value = interpolated.unwrap_or(midpoint);
            let trial = self.trial(value, problem)?;
            if trial.accepted {
                return self.replay(trial, problem);
            }
            let site = self.site(self.outputs[0]);
            let replaced_low = if trial.sign == low.sign {
                flat = trial.residual.eqv(&low.residual, site)?;
                low = trial;
                true
            } else if trial.sign == high.sign {
                flat = trial.residual.eqv(&high.residual, site)?;
                high = trial;
                false
            } else {
                // Strict zero tolerance refuses even an exactly zero residual;
                // leave the proved opposite-sign bracket intact.
                return Err(invalid("no_progress"));
            };
            let one = Exact::one;
            if replaced_low {
                weights.0 = one();
            } else {
                weights.1 = one();
            }
            // The endpoint not replaced was kept; kept by two interpolation
            // steps in a row, its residual weight halves. A midpoint step
            // does not count.
            if interpolated.is_some() && kept == Some(replaced_low) {
                let stale = if replaced_low {
                    &mut weights.1
                } else {
                    &mut weights.0
                };
                *stale = stale.mul(&Exact::half(), site)?;
            }
            if interpolated.is_some() {
                kept = Some(replaced_low);
            }
            if interpolated.is_some() {
                widths.push(upper - lower);
            } else {
                widths.clear();
            }
        }
    }

    /// The weighted false-position point of a bracket, as the nearest float,
    /// or None if it cannot be formed.
    fn illinois(
        &self,
        low: &Trial,
        high: &Trial,
        weights: &(Exact, Exact),
    ) -> Result<Option<f64>, Failure> {
        let site = self.site(self.outputs[0]);
        let low_residual = low.residual.mul(&weights.0, site)?;
        let high_residual = high.residual.mul(&weights.1, site)?;
        let spread = high_residual.sub(&low_residual, site)?;
        if spread.eqv(&Exact::zero(), site)? {
            return Ok(None);
        }
        let width = high.coordinate.sub(&low.coordinate, site)?;
        let step = low_residual.mul(&width, site)?.quotient(&spread, site)?;
        let point = low.coordinate.sub(&step, site)?;
        Ok(point
            .to_f64(self.meter)
            .ok()
            .filter(|value| value.is_finite()))
    }
}

fn validate_outputs(
    graph: &ExactGraph,
    outputs: &[NodeId],
    meter: &WorkMeter,
) -> Result<(), Failure> {
    if outputs.is_empty() {
        return Err(invalid("invalid_config"));
    }
    for &node in outputs {
        meter.charge(1).ok_or_else(|| {
            OperationSite {
                node,
                meter: Some(meter),
            }
            .limit()
        })?;
        if !graph.data.nodes.contains_key(&node) {
            return Err(Failure::Invalid("node_not_found", Some(node)));
        }
    }
    Ok(())
}

fn evaluate_prepared(
    snapshot: ExactRuntime<'_>,
    outputs: &[NodeId],
    require: &[&str],
    conditional: &[(NodeId, String)],
    meter: &WorkMeter,
) -> Result<Exact, Failure> {
    use crate::structured_error::ErrorStage;
    let mut point = Runtime::with_inputs(
        &snapshot.graph.data,
        snapshot.status,
        snapshot.inputs,
        meter,
    );
    point
        .check_require(require)
        .map_err(|error| Failure::from(error).at_stage(ErrorStage::Invariant))?;
    // A fact the return did not supply is required where its condition line
    // reads 1 at this prepared point, as the public preflight decides it.
    for (line, fact) in conditional {
        let site = OperationSite {
            node: *line,
            meter: Some(meter),
        };
        let needed = point
            .resolve(*line)
            .and_then(|value| value.ge(&Exact::half(), site))
            .map_err(|error| Failure::from(error).at_stage(ErrorStage::Invariant))?;
        if needed {
            return Err(Failure::from(EvalError::RequiredFact(fact.clone()))
                .at_stage(ErrorStage::Invariant));
        }
    }
    let sum = outputs.iter().try_fold(Exact::zero(), |sum, &node| {
        sum.add(
            &point.resolve(node)?,
            OperationSite {
                node,
                meter: Some(meter),
            },
        )
    });
    sum.map_err(|error| Failure::from(error).at_stage(ErrorStage::Point))
}

fn opposite(a: &Trial, b: &Trial) -> bool {
    matches!(
        (a.sign, b.sign),
        (Ordering::Less, Ordering::Greater) | (Ordering::Greater, Ordering::Less)
    )
}

#[cfg(test)]
mod natural_tests;
