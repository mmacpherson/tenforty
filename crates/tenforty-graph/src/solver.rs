use crate::autodiff::gradient_sum_outputs;
use crate::eval::{EvalError, Runtime};
use crate::graph::NodeId;
use thiserror::Error;

#[derive(Debug, Error)]
pub enum SolveError {
    #[error("Evaluation error: {0}")]
    Eval(#[from] EvalError),
    #[error("Failed to converge after {0} iterations")]
    NoConvergence(u32),
    #[error("Zero gradient encountered")]
    ZeroGradient,
    #[error("Solver repeated an input without satisfying the exact output residual")]
    RepeatedIterate,
    #[error("No exact target found before the bisection interval collapsed")]
    UnattainableTarget,
}

pub struct SolverConfig {
    pub max_iterations: u32,
    pub tolerance: f64,
    pub min_step: f64,
    pub max_step: f64,
    pub lower_bound: Option<f64>,
    pub upper_bound: Option<f64>,
}

impl Default for SolverConfig {
    fn default() -> Self {
        SolverConfig {
            max_iterations: 100,
            tolerance: 1e-6,
            min_step: 1e-10,
            max_step: 1e10,
            lower_bound: Some(0.0), // Tax inputs are non-negative
            upper_bound: None,
        }
    }
}

/// Find the input value that produces a target output.
/// Uses Newton's method with autodiff gradients. On a plateau, the first
/// residual-satisfying iterate is returned; it need not recover an original
/// input or select the plateau's lower endpoint. No nearest-target relaxation
/// is performed for quantized outputs.
pub fn solve(
    runtime: &mut Runtime,
    output: NodeId,
    target: f64,
    input: NodeId,
    initial_guess: f64,
) -> Result<f64, SolveError> {
    solve_multi(runtime, output, target, &[input], initial_guess)
}

/// Solve for the value of a quantity that is written into several input nodes.
///
/// One natural input can feed more than one node — wage income reaches both
/// the 1040 wage line and Form 8959's Medicare wages. Solving for such a
/// quantity has to assign each trial value to every one of those nodes and
/// step on their combined derivative; varying only the first would search
/// along a slope the model does not actually have.
pub fn solve_multi(
    runtime: &mut Runtime,
    output: NodeId,
    target: f64,
    inputs: &[NodeId],
    initial_guess: f64,
) -> Result<f64, SolveError> {
    solve_multi_output(runtime, &[output], target, inputs, initial_guess)
}

/// Solve for an input quantity against the sum of several output nodes.
pub fn solve_multi_output(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    target: f64,
    inputs: &[NodeId],
    initial_guess: f64,
) -> Result<f64, SolveError> {
    solve_multi_output_with_config(
        runtime,
        outputs,
        target,
        inputs,
        initial_guess,
        &SolverConfig::default(),
    )
}

pub fn solve_multi_output_with_config(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    target: f64,
    inputs: &[NodeId],
    initial_guess: f64,
    config: &SolverConfig,
) -> Result<f64, SolveError> {
    for &input in inputs {
        runtime.graph().require_continuous_axis(input)?;
    }
    let originals = runtime.graph().has_fact_schema().then(|| {
        inputs
            .iter()
            .map(|&input| (input, runtime.input_value(input)))
            .collect::<Vec<_>>()
    });
    let result = solve_current(runtime, outputs, target, inputs, initial_guess, config);
    if result.is_err() {
        for (input, value) in originals.into_iter().flatten() {
            runtime.restore_input(input, value);
        }
    }
    result
}

fn solve_current(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    target: f64,
    inputs: &[NodeId],
    initial_guess: f64,
    config: &SolverConfig,
) -> Result<f64, SolveError> {
    let mut x = initial_guess;
    let mut visited = std::collections::HashSet::new();
    let mut below_target: Option<f64> = None;
    let mut above_target: Option<f64> = None;

    for _ in 0..config.max_iterations {
        let error = residual(runtime, outputs, inputs, target, x)?;

        if error.abs() < config.tolerance {
            return Ok(x);
        }
        if error < 0.0 {
            below_target = Some(x);
        } else {
            above_target = Some(x);
        }
        if !visited.insert(x.to_bits()) {
            return bisect_newton_bracket(
                runtime,
                outputs,
                inputs,
                target,
                below_target.zip(above_target),
                config,
                SolveError::RepeatedIterate,
            );
        }

        for &input in inputs {
            runtime.set_by_id(input, x)?;
        }
        let grad = gradient_sum_outputs(runtime, outputs, inputs)?;

        if grad.abs() < config.min_step {
            return bisect_newton_bracket(
                runtime,
                outputs,
                inputs,
                target,
                below_target.zip(above_target),
                config,
                SolveError::ZeroGradient,
            );
        }

        let step = error / grad;
        let clamped_step = step.clamp(-config.max_step, config.max_step);
        x -= clamped_step;

        if let Some(lb) = config.lower_bound {
            x = x.max(lb);
        }
        if let Some(ub) = config.upper_bound {
            x = x.min(ub);
        }
    }

    Err(SolveError::NoConvergence(config.max_iterations))
}

fn residual(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    inputs: &[NodeId],
    target: f64,
    x: f64,
) -> Result<f64, SolveError> {
    for &input in inputs {
        runtime.set_by_id(input, x)?;
    }
    let y = outputs.iter().try_fold(0.0, |sum, output| {
        runtime.eval_node(*output).map(|value| sum + value)
    })?;
    Ok(y - target)
}

/// Safeguard for a Newton stall (zero planning gradient or a repeated iterate).
///
/// When Newton has already evaluated one input below the target and one above
/// it, bisect between them. Like `solve_bisection`, only an exact residual is
/// accepted. If the bracket collapses to floating-point midpoint stagnation
/// without one, or there is no bracket, Newton's own stall error is returned.
/// The bisection takes at most `config.max_iterations` midpoints, then reports
/// `NoConvergence` as Newton does.
fn bisect_newton_bracket(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    inputs: &[NodeId],
    target: f64,
    bracket: Option<(f64, f64)>,
    config: &SolverConfig,
    stall: SolveError,
) -> Result<f64, SolveError> {
    let Some((mut below, mut above)) = bracket else {
        return Err(stall);
    };
    for _ in 0..config.max_iterations {
        let mid = below + (above - below) / 2.0;
        if mid == below || mid == above {
            return Err(stall);
        }
        let error = residual(runtime, outputs, inputs, target, mid)?;
        if error.abs() < config.tolerance {
            return Ok(mid);
        }
        if error < 0.0 {
            below = mid;
        } else {
            above = mid;
        }
    }
    Err(SolveError::NoConvergence(config.max_iterations))
}

pub fn solve_with_config(
    runtime: &mut Runtime,
    output: NodeId,
    target: f64,
    inputs: &[NodeId],
    initial_guess: f64,
    config: &SolverConfig,
) -> Result<f64, SolveError> {
    solve_multi_output_with_config(runtime, &[output], target, inputs, initial_guess, config)
}

/// Binary search fallback for non-smooth regions.
/// Requires knowing bounds where the output crosses the target.
#[allow(clippy::too_many_arguments)]
pub fn solve_bisection(
    runtime: &mut Runtime,
    output: NodeId,
    target: f64,
    input: NodeId,
    low: f64,
    high: f64,
    tolerance: f64,
    max_iterations: u32,
) -> Result<f64, SolveError> {
    runtime.graph().require_continuous_axis(input)?;
    let supplied = runtime.input_value(input);
    let result = bisect_current(
        runtime,
        output,
        target,
        input,
        low,
        high,
        tolerance,
        max_iterations,
    );
    if result.is_err() && runtime.graph().has_fact_schema() {
        runtime.restore_input(input, supplied);
    }
    result
}

#[allow(clippy::too_many_arguments)]
fn bisect_current(
    runtime: &mut Runtime,
    output: NodeId,
    target: f64,
    input: NodeId,
    mut low: f64,
    mut high: f64,
    tolerance: f64,
    max_iterations: u32,
) -> Result<f64, SolveError> {
    for endpoint in [low, high] {
        runtime.set_by_id(input, endpoint)?;
        if (runtime.eval_node(output)? - target).abs() < tolerance {
            return Ok(endpoint);
        }
    }
    for _ in 0..max_iterations {
        let mid = (low + high) / 2.0;

        runtime.set_by_id(input, mid)?;
        let y = runtime.eval_node(output)?;
        if (y - target).abs() < tolerance {
            return Ok(mid);
        }
        if mid == low || mid == high {
            return Err(SolveError::UnattainableTarget);
        }

        runtime.set_by_id(input, low)?;
        let y_low = runtime.eval_node(output)?;
        if (y_low - target).abs() < tolerance {
            return Ok(low);
        }

        if (y - target).signum() == (y_low - target).signum() {
            low = mid;
        } else {
            high = mid;
        }
    }

    Err(SolveError::NoConvergence(max_iterations))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::graph::{Bracket, BracketTable, ByStatus, FilingStatus, Graph, Node, Op};
    use std::collections::HashMap;

    fn linear_graph() -> Graph {
        let mut nodes = HashMap::new();
        nodes.insert(
            0,
            Node {
                id: 0,
                op: Op::Input,
                name: Some("x".to_string()),
            },
        );
        nodes.insert(
            1,
            Node {
                id: 1,
                op: Op::Literal { value: 2.0 },
                name: None,
            },
        );
        nodes.insert(
            2,
            Node {
                id: 2,
                op: Op::Mul { left: 0, right: 1 },
                name: Some("y".to_string()),
            },
        );
        nodes.insert(
            3,
            Node {
                id: 3,
                op: Op::Literal { value: 10.0 },
                name: None,
            },
        );
        nodes.insert(
            4,
            Node {
                id: 4,
                op: Op::Add { left: 2, right: 3 },
                name: Some("output".to_string()),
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

    fn tax_graph() -> Graph {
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
                op: Op::BracketTax {
                    table: "federal".to_string(),
                    income: 0,
                },
                name: Some("tax".to_string()),
            },
        );

        let mut tables = HashMap::new();
        tables.insert(
            "federal".to_string(),
            BracketTable {
                brackets: ByStatus::uniform(vec![
                    Bracket {
                        threshold: 10000.0,
                        rate: 0.10,
                    },
                    Bracket {
                        threshold: 40000.0,
                        rate: 0.20,
                    },
                    Bracket {
                        threshold: f64::INFINITY,
                        rate: 0.30,
                    },
                ]),
            },
        );

        Graph {
            meta: None,
            nodes: nodes.into(),
            imports: vec![],
            tables,
            inputs: vec![0],
            outputs: vec![1],
            invariants: vec![],
        }
    }

    #[test]
    fn test_solve_linear() {
        let graph = linear_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        let x = solve(&mut runtime, 4, 100.0, 0, 0.0).unwrap();
        assert!((x - 45.0).abs() < 1e-6);
    }

    #[test]
    fn test_solve_multi_output() {
        let graph = linear_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        let x = solve_multi_output(&mut runtime, &[2, 4], 100.0, &[0], 0.0).unwrap();
        assert!((x - 22.5).abs() < 1e-6);
    }

    #[test]
    fn test_solve_tax() {
        let graph = tax_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        let tax_at_25k = 10000.0 * 0.10 + 15000.0 * 0.20;
        let income = solve(&mut runtime, 1, tax_at_25k, 0, 20000.0).unwrap();
        assert!((income - 25000.0).abs() < 1.0);
    }

    #[test]
    fn test_solve_bisection() {
        let graph = linear_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        let x = solve_bisection(&mut runtime, 4, 100.0, 0, 0.0, 100.0, 1e-6, 100).unwrap();
        assert!((x - 45.0).abs() < 1e-5);
    }

    #[test]
    fn test_solve_with_lower_bound() {
        let graph = linear_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        // y = 2x + 10, solve for target = 5 would give x = -2.5
        // but with lower bound of 0, should get x = 0
        let config = SolverConfig {
            lower_bound: Some(0.0),
            ..Default::default()
        };
        let result = solve_with_config(&mut runtime, 4, 5.0, &[0], 10.0, &config);
        // Should not converge since target is unreachable with x >= 0
        assert!(result.is_err());
    }

    #[test]
    fn test_newton_bracket_bisection_honours_the_iteration_limit() {
        let graph = linear_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        let limited = SolverConfig {
            max_iterations: 1,
            ..Default::default()
        };

        let exhausted = bisect_newton_bracket(
            &mut runtime,
            &[4],
            &[0],
            100.0,
            Some((0.0, 100.0)),
            &limited,
            SolveError::ZeroGradient,
        );
        assert!(matches!(exhausted, Err(SolveError::NoConvergence(1))));

        let solved = bisect_newton_bracket(
            &mut runtime,
            &[4],
            &[0],
            100.0,
            Some((0.0, 100.0)),
            &SolverConfig::default(),
            SolveError::ZeroGradient,
        )
        .unwrap();
        assert!((solved - 45.0).abs() < 1e-6);
    }

    #[test]
    fn test_solve_respects_non_negativity() {
        let graph = tax_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        // With default config (lower_bound = 0), solution should be non-negative
        let income = solve(&mut runtime, 1, 1000.0, 0, 50000.0).unwrap();
        assert!(income >= 0.0);
    }
}
