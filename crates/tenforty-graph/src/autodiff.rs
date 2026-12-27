use crate::eval::{EvalError, NodeHashBuilder, NodeMap, NodeSet, Runtime};
use crate::graph::{NodeId, Op};
use crate::operations::{self, Boundary, Context, DirectionResolver, Jet, Mode, Tangent};
use std::collections::HashMap;

/// Compute the adjoint of every node with respect to an output node.
///
/// One reverse-mode pass produces the partial derivative of `output` with
/// respect to every node on its active dependency path, so callers wanting
/// several partials should take this map rather than calling [`gradient`]
/// repeatedly.
pub fn adjoints(runtime: &mut Runtime, output: NodeId) -> Result<HashMap<NodeId, f64>, EvalError> {
    let (adjoints, _) = adjoints_with_order(runtime, output, Mode::Planning)?;
    Ok(adjoints.into_iter().collect())
}

fn adjoints_with_order(
    runtime: &mut Runtime,
    output: NodeId,
    mode: Mode,
) -> Result<(NodeMap<f64>, Vec<NodeId>), EvalError> {
    runtime.eval_node(output)?;

    let order = runtime
        .graph()
        .reachable_topological_order(&[output], runtime.filing_status())?;
    let values = runtime.get_all_values();

    let mut adjoints = NodeMap::default();
    adjoints.insert(output, 1.0);

    for &node_id in order.iter().rev() {
        let adj = *adjoints.get(&node_id).unwrap_or(&0.0);
        if adj == 0.0 {
            continue;
        }

        let node = match runtime.graph().nodes.get(&node_id) {
            Some(n) => n,
            None => continue,
        };

        backprop(&node.op, node_id, adj, values, runtime, mode, &mut adjoints)?;
    }

    Ok((adjoints, order))
}

/// Compute the gradient of an output node with respect to an input node.
/// Uses reverse-mode automatic differentiation on ordinary smooth paths and a
/// right-hand numerical derivative at ordinary active kinks. Table quantization
/// instead composes identity planning tangents with directional tie rules.
pub fn gradient(runtime: &mut Runtime, output: NodeId, input: NodeId) -> Result<f64, EvalError> {
    gradient_sum(runtime, output, &[input])
}

/// Compute the total derivative of an output with respect to a quantity that
/// is written into several input nodes at once.
///
/// One natural input often feeds more than one node — wage income reaches both
/// the 1040 wage line and Form 8959's Medicare wages. Setting such a quantity
/// assigns the same value to every one of those nodes, so by the chain rule
/// its total derivative is the sum of the individual partials. Taking only the
/// first node silently omits whatever the others contribute.
///
/// Ordinary smooth paths cost a single backward pass regardless of how many
/// inputs are named. Table paths additionally propagate grouped directions.
/// Nodes absent from the graph contribute nothing.
pub fn gradient_sum(
    runtime: &mut Runtime,
    output: NodeId,
    inputs: &[NodeId],
) -> Result<f64, EvalError> {
    Ok(gradient_slices(runtime, output, &[inputs])?[0])
}

/// Compute grouped sensitivities, sharing a reverse pass on ordinary paths.
///
/// Each inner slice names every graph node written by one natural input. In
/// smooth regions all groups are read from the same adjoint map. A group whose
/// requested path reaches an active piecewise boundary instead receives the
/// same composed right-hand directional derivative as [`gradient_sum`]. Table
/// outputs use a directional planning pass per group.
fn gradient_slices(
    runtime: &mut Runtime,
    output: NodeId,
    input_groups: &[&[NodeId]],
) -> Result<Vec<f64>, EvalError> {
    for &input in input_groups.iter().flat_map(|group| group.iter()) {
        runtime.graph().require_continuous_axis(input)?;
    }
    let (adjoints, order) = adjoints_with_order(runtime, output, Mode::Planning)?;
    let mut table_paths = NodeSet::default();
    for &id in &order {
        let Some(node) = runtime.graph().nodes.get(&id) else {
            continue;
        };
        let dependencies = match &node.op {
            Op::ByStatus { values } => vec![*values.get(runtime.filing_status())],
            other => other.dependencies(),
        };
        if matches!(node.op, Op::TaxTableQuantize { .. })
            || dependencies.iter().any(|id| table_paths.contains(id))
        {
            table_paths.insert(id);
        }
    }
    let mut gradients = Vec::with_capacity(input_groups.len());

    for inputs in input_groups {
        if table_paths.contains(&output) {
            let mut cache = DirectionalCache::default();
            let (_, Tangent(tangent)) =
                table_directional(runtime, output, inputs, Mode::Planning, &mut cache)?;
            gradients.push(tangent);
            continue;
        }
        let reverse_gradient = inputs
            .iter()
            .map(|input| adjoints.get(input).copied().unwrap_or(0.0))
            .sum();
        let gradient = if has_active_kink(runtime, &adjoints, inputs, &order)? {
            forward_gradient(runtime, output, inputs)?
        } else {
            reverse_gradient
        };
        gradients.push(gradient);
    }

    Ok(gradients)
}

type DirectionalCache = HashMap<(NodeId, Mode), Result<Jet, EvalError>, NodeHashBuilder>;

/// One cache belongs to one input group and keeps true and planning jets
/// separate. Only point values reach the ordinary runtime.
struct DirectionPass<'a, 'g, S> {
    runtime: &'a mut Runtime<'g>,
    seed: S,
    cache: &'a mut DirectionalCache,
    #[cfg(test)]
    trace: Option<&'a mut DirectionTrace>,
    #[cfg(test)]
    speculative: bool,
}

impl<S: Fn(NodeId) -> f64> DirectionResolver for DirectionPass<'_, '_, S> {
    fn jet(&mut self, id: NodeId, mode: Mode) -> Result<Jet, EvalError> {
        #[cfg(test)]
        if let Some(trace) = self.trace.as_deref_mut() {
            trace.requests.push((id, mode, self.speculative));
            if self.speculative {
                if let Some(remaining) = &mut trace.probe_budget {
                    if *remaining == 0 {
                        return Err(EvalError::ResourceLimit(id));
                    }
                    *remaining -= 1;
                }
            }
        }
        let key = (id, mode);
        if let Some(result) = self.cache.get(&key) {
            return result.clone();
        }
        let context = Context {
            graph: self.runtime.graph(),
            status: self.runtime.filing_status(),
        };
        let result = match context.graph.nodes.get(&id) {
            Some(node) => operations::direction(&node.op, id, context, mode, self)
                .map(|(value, Tangent(tangent))| (value, Tangent(tangent + (self.seed)(id)))),
            None => Err(EvalError::NodeNotFound(id)),
        };
        #[cfg(test)]
        if let (Some(trace), Err(error)) = (self.trace.as_deref_mut(), &result) {
            trace.errors.push(error.clone());
        }
        #[cfg(test)]
        crate::operations::count_derivative_record();
        self.cache.insert(key, result.clone());
        result
    }

    fn input(&mut self, id: NodeId) -> Result<f64, EvalError> {
        self.runtime.eval_node(id)
    }

    fn present(&self, id: NodeId) -> bool {
        self.runtime.input_value(id).is_some()
    }

    #[cfg(test)]
    fn probe(&mut self, id: NodeId, mode: Mode) -> Result<Jet, EvalError> {
        let prior = std::mem::replace(&mut self.speculative, true);
        let result = self.jet(id, mode);
        self.speculative = prior;
        result
    }
}

fn table_directional(
    runtime: &mut Runtime,
    id: NodeId,
    inputs: &[NodeId],
    mode: Mode,
    cache: &mut DirectionalCache,
) -> Result<Jet, EvalError> {
    DirectionPass {
        runtime,
        seed: |id| inputs.iter().filter(|&&input| input == id).count() as f64,
        cache,
        #[cfg(test)]
        trace: None,
        #[cfg(test)]
        speculative: false,
    }
    .jet(id, mode)
}

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
pub(crate) fn benchmark_directional(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    groups: &[Vec<NodeId>],
    mode: Mode,
) -> Result<Vec<Jet>, EvalError> {
    for &output in outputs {
        runtime.eval_node(output)?;
    }
    let mut jets = Vec::new();
    for group in groups {
        let mut cache = DirectionalCache::default();
        for &output in outputs {
            jets.push(table_directional(runtime, output, group, mode, &mut cache)?);
        }
    }
    Ok(jets)
}

#[cfg(test)]
#[derive(Default)]
pub(crate) struct DirectionTrace {
    pub requests: Vec<(NodeId, Mode, bool)>,
    pub errors: Vec<EvalError>,
    pub probe_budget: Option<u64>,
}

#[cfg(test)]
pub(crate) fn traced_direction(
    runtime: &mut Runtime,
    id: NodeId,
    seeds: &[(NodeId, f64)],
    mode: Mode,
    trace: &mut DirectionTrace,
) -> Result<Jet, EvalError> {
    DirectionPass {
        runtime,
        seed: |id| {
            seeds
                .iter()
                .filter(|(node, _)| *node == id)
                .map(|(_, delta)| *delta)
                .sum()
        },
        cache: &mut DirectionalCache::default(),
        trace: Some(trace),
        speculative: false,
    }
    .jet(id, mode)
}

#[cfg(test)]
pub(crate) fn true_adjoints(
    runtime: &mut Runtime,
    output: NodeId,
) -> Result<NodeMap<f64>, EvalError> {
    adjoints_with_order(runtime, output, Mode::True).map(|(adjoints, _)| adjoints)
}

/// Compute grouped derivatives of one output.
///
/// This is the vector form of [`gradient_sum`]: on ordinary smooth outputs one
/// reverse traversal supplies every group. Table planning outputs additionally
/// compose a directional pass per group.
pub fn gradient_sums(
    runtime: &mut Runtime,
    output: NodeId,
    input_groups: &[Vec<NodeId>],
) -> Result<Vec<f64>, EvalError> {
    let input_slices: Vec<_> = input_groups.iter().map(Vec::as_slice).collect();
    gradient_slices(runtime, output, &input_slices)
}

/// Identify whether the directional trace describes the actual gradient
/// dispatch or is a diagnostic replay for a non-table output.
#[cfg(feature = "python")]
pub(crate) fn gradient_method(
    runtime: &mut Runtime,
    output: NodeId,
    inputs: &[NodeId],
) -> Result<&'static str, EvalError> {
    for &axis in inputs {
        runtime.graph().require_continuous_axis(axis)?;
    }
    let (adjoints, order) = adjoints_with_order(runtime, output, Mode::Planning)?;
    // For one output the order contains only its status-resolved ancestors.
    if order.iter().any(|id| {
        runtime
            .graph()
            .nodes
            .get(id)
            .is_some_and(|n| matches!(n.op, Op::TaxTableQuantize { .. }))
    }) {
        Ok("directional")
    } else if has_active_kink(runtime, &adjoints, inputs, &order)? {
        Ok("forward")
    } else {
        Ok("reverse")
    }
}

fn has_active_kink(
    runtime: &Runtime,
    adjoints: &NodeMap<f64>,
    inputs: &[NodeId],
    order: &[NodeId],
) -> Result<bool, EvalError> {
    let active_nodes: NodeSet = order.iter().copied().collect();
    let mut reachable: NodeSet = inputs
        .iter()
        .copied()
        .filter(|input| active_nodes.contains(input))
        .collect();
    let values = runtime.get_all_values();

    for &node_id in order {
        let Some(node) = runtime.graph().nodes.get(&node_id) else {
            continue;
        };
        if node
            .op
            .dependencies()
            .iter()
            .any(|dependency| reachable.contains(dependency))
        {
            reachable.insert(node_id);
        }

        if !reachable.contains(&node_id) || adjoints.get(&node_id).copied().unwrap_or(0.0) == 0.0 {
            continue;
        }

        let boundary = operations::boundary(
            &node.op,
            node_id,
            Context {
                graph: runtime.graph(),
                status: runtime.filing_status(),
            },
            |id| values.get(&id).copied().unwrap_or(0.0),
        )?;
        let is_tie = match boundary {
            Boundary::ContinuousTie => true,
            Boundary::Deferred(cond) => reachable.contains(&cond),
            Boundary::Smooth | Boundary::Jump => false,
        };
        if is_tie {
            return Ok(true);
        }
    }

    Ok(false)
}

fn forward_gradient(
    runtime: &mut Runtime,
    output: NodeId,
    inputs: &[NodeId],
) -> Result<f64, EvalError> {
    let originals: Vec<_> = inputs
        .iter()
        .map(|input| {
            (
                *input,
                runtime.input_value(*input),
                original_value(runtime, *input),
            )
        })
        .collect();
    let scale = originals
        .iter()
        .map(|(_, _, value)| value.abs())
        .fold(1.0, f64::max);
    let epsilon = (scale * f64::EPSILON.sqrt()).max(1e-4);
    let f_plus = (|| {
        for (input, _, original) in &originals {
            runtime.set_by_id(*input, original + epsilon)?;
        }
        runtime.eval_node(output)
    })();
    for (input, supplied, original) in originals {
        let restore = if runtime.graph().has_fact_schema() {
            supplied
        } else {
            Some(original)
        };
        runtime.restore_input(input, restore);
    }
    let f_original = runtime.eval_node(output);
    Ok((f_plus? - f_original?) / epsilon)
}

fn original_value(runtime: &Runtime, node_id: NodeId) -> f64 {
    runtime
        .input_value(node_id)
        .or_else(|| runtime.get_all_values().get(&node_id).copied())
        .unwrap_or(0.0)
}

/// Compute the derivative of the sum of several outputs with respect to a
/// quantity written into several input nodes.
pub fn gradient_sum_outputs(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    inputs: &[NodeId],
) -> Result<f64, EvalError> {
    Ok(gradient_slices_outputs(runtime, outputs, &[inputs])?[0])
}

fn gradient_slices_outputs(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    input_groups: &[&[NodeId]],
) -> Result<Vec<f64>, EvalError> {
    let mut gradients = vec![0.0; input_groups.len()];
    for output in outputs {
        for (total, partial) in
            gradients
                .iter_mut()
                .zip(gradient_slices(runtime, *output, input_groups)?)
        {
            *total += partial;
        }
    }
    Ok(gradients)
}

/// Compute grouped derivatives of a sum of outputs.
///
/// Ordinary smooth outputs cost one reverse traversal each, independent of the
/// number of natural-input groups. Table outputs add grouped directional passes.
pub fn gradient_sums_outputs(
    runtime: &mut Runtime,
    outputs: &[NodeId],
    input_groups: &[Vec<NodeId>],
) -> Result<Vec<f64>, EvalError> {
    let input_slices: Vec<_> = input_groups.iter().map(Vec::as_slice).collect();
    gradient_slices_outputs(runtime, outputs, &input_slices)
}

fn backprop(
    op: &Op,
    node_id: NodeId,
    adj: f64,
    values: &NodeMap<f64>,
    runtime: &Runtime,
    mode: Mode,
    adjoints: &mut NodeMap<f64>,
) -> Result<(), EvalError> {
    operations::partials(
        op,
        node_id,
        Context {
            graph: runtime.graph(),
            status: runtime.filing_status(),
        },
        mode,
        |id| values.get(&id).copied().unwrap_or(0.0),
        |id, partial| {
            let accumulated = adjoints.entry(id).or_insert(0.0);
            *accumulated = partial.accumulate(node_id, &adj, accumulated)?;
            Ok(())
        },
    )
}

/// Compute numerical gradient for verification.
pub fn numerical_gradient(
    runtime: &mut Runtime,
    output: NodeId,
    input: NodeId,
    epsilon: f64,
) -> Result<f64, EvalError> {
    runtime.graph().require_continuous_axis(input)?;
    runtime.eval_node(output)?;
    let original = original_value(runtime, input);
    let supplied = runtime.input_value(input);
    let values = (|| {
        runtime.set_by_id(input, original + epsilon)?;
        let plus = runtime.eval_node(output)?;
        runtime.set_by_id(input, original - epsilon)?;
        let minus = runtime.eval_node(output)?;
        Ok::<_, EvalError>((plus, minus))
    })();
    let restore = if runtime.graph().has_fact_schema() {
        supplied
    } else {
        Some(original)
    };
    runtime.restore_input(input, restore);
    let (plus, minus) = values?;
    runtime.eval_node(output)?;
    Ok((plus - minus) / (2.0 * epsilon))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::graph::{Bracket, BracketTable, ByStatus, FilingStatus, Graph, Node};
    use std::collections::HashMap;

    #[test]
    fn directional_cache_retains_failed_subtrees_in_both_modes() {
        let mut graph = simple_arithmetic_graph();
        graph.nodes.insert(
            2,
            Node {
                id: 2,
                name: Some("invalid".into()),
                op: Op::Div { left: 1, right: 3 },
            },
        );
        graph.nodes.insert(
            3,
            Node {
                id: 3,
                name: Some("zero".into()),
                op: Op::Literal { value: 0.0 },
            },
        );
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        let mut cache = DirectionalCache::default();
        for mode in [Mode::True, Mode::Planning] {
            for _ in 0..20 {
                assert!(matches!(
                    table_directional(&mut runtime, 2, &[0], mode, &mut cache),
                    Err(EvalError::DivisionByZero(2))
                ));
                assert!(matches!(
                    cache.get(&(2, mode)),
                    Some(Err(EvalError::DivisionByZero(2)))
                ));
            }
        }
        assert_eq!(cache.len(), 6);
    }

    fn simple_arithmetic_graph() -> Graph {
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
                name: Some("two".to_string()),
            },
        );
        nodes.insert(
            2,
            Node {
                id: 2,
                op: Op::Mul { left: 0, right: 1 },
                name: Some("double".to_string()),
            },
        );

        Graph {
            meta: None,
            nodes: nodes.into(),
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0],
            outputs: vec![2],
            invariants: vec![],
        }
    }

    fn coincident_max_graph() -> Graph {
        let nodes = [
            (0, Op::Input, Some("x")),
            (1, Op::Literal { value: 0.0 }, Some("zero")),
            (2, Op::Neg { arg: 0 }, Some("negative_x")),
            (3, Op::Max { left: 1, right: 0 }, Some("positive_x")),
            (
                4,
                Op::Max { left: 1, right: 2 },
                Some("positive_negative_x"),
            ),
            (5, Op::Literal { value: 11.0 }, Some("other_income")),
            (
                6,
                Op::Sub { left: 5, right: 4 },
                Some("income_above_remaining_threshold"),
            ),
            (
                7,
                Op::Max { left: 1, right: 6 },
                Some("positive_other_income"),
            ),
            (8, Op::Add { left: 3, right: 7 }, Some("combined")),
        ]
        .into_iter()
        .map(|(id, op, name)| {
            (
                id,
                Node {
                    id,
                    op,
                    name: name.map(str::to_string),
                },
            )
        })
        .collect();

        Graph {
            meta: None,
            nodes,
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0],
            outputs: vec![8],
            invariants: vec![],
        }
    }

    fn limited_max_graph() -> Graph {
        let nodes = [
            (0, Op::Input, Some("x")),
            (1, Op::Literal { value: 0.0 }, Some("zero")),
            (2, Op::Max { left: 1, right: 0 }, Some("positive_x")),
            (3, Op::Literal { value: 10.0 }, Some("threshold")),
            (4, Op::Sub { left: 0, right: 3 }, Some("above_threshold")),
            (
                5,
                Op::Max { left: 1, right: 4 },
                Some("positive_above_threshold"),
            ),
            (6, Op::Min { left: 2, right: 5 }, Some("limited_amount")),
        ]
        .into_iter()
        .map(|(id, op, name)| {
            (
                id,
                Node {
                    id,
                    op,
                    name: name.map(str::to_string),
                },
            )
        })
        .collect();

        Graph {
            meta: None,
            nodes,
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0],
            outputs: vec![6],
            invariants: vec![],
        }
    }

    fn disjoint_fanout_graph() -> Graph {
        let nodes = [
            (0, Op::Input, Some("federal_input")),
            (1, Op::Input, Some("state_input")),
            (2, Op::Literal { value: 0.0 }, Some("zero")),
            (3, Op::Max { left: 2, right: 0 }, Some("federal_output")),
            (4, Op::Literal { value: 10.0 }, Some("state_deduction")),
            (
                5,
                Op::Sub { left: 1, right: 4 },
                Some("state_taxable_income"),
            ),
            (6, Op::Max { left: 2, right: 5 }, Some("state_output")),
        ]
        .into_iter()
        .map(|(id, op, name)| {
            (
                id,
                Node {
                    id,
                    op,
                    name: name.map(str::to_string),
                },
            )
        })
        .collect();

        Graph {
            meta: None,
            nodes,
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0, 1],
            outputs: vec![3, 6],
            invariants: vec![],
        }
    }

    fn minimum_graph() -> Graph {
        let nodes = [
            (0, Op::Input, Some("x")),
            (1, Op::Literal { value: 0.0 }, Some("zero")),
            (2, Op::Min { left: 0, right: 1 }, Some("nonpositive_x")),
        ]
        .into_iter()
        .map(|(id, op, name)| {
            (
                id,
                Node {
                    id,
                    op,
                    name: name.map(str::to_string),
                },
            )
        })
        .collect();

        Graph {
            meta: None,
            nodes,
            imports: vec![],
            tables: HashMap::new(),
            inputs: vec![0],
            outputs: vec![2],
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
    fn test_gradient_multiply() {
        let graph = simple_arithmetic_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 5.0).unwrap();

        let grad = gradient(&mut runtime, 2, 0).unwrap();
        assert_eq!(grad, 2.0);
    }

    #[test]
    fn test_gradient_sum_outputs() {
        let graph = simple_arithmetic_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 5.0).unwrap();

        let grad = gradient_sum_outputs(&mut runtime, &[0, 2], &[0]).unwrap();
        assert_eq!(grad, 3.0);
    }

    #[test]
    fn test_gradient_sum_outputs_preserves_inputs_outside_each_output_path() {
        let graph = disjoint_fanout_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();
        runtime.set_by_id(1, 50.0).unwrap();

        let grad = gradient_sum_outputs(&mut runtime, &[3, 6], &[0, 1]).unwrap();

        assert_eq!(grad, 2.0);
        assert_eq!(runtime.input_value(0), Some(0.0));
        assert_eq!(runtime.input_value(1), Some(50.0));
        assert_eq!(runtime.eval_node(6).unwrap(), 40.0);
    }

    #[test]
    fn test_grouped_gradients_preserve_inputs_and_kink_semantics() {
        let graph = disjoint_fanout_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();
        runtime.set_by_id(1, 50.0).unwrap();

        let gradients =
            gradient_sums_outputs(&mut runtime, &[3, 6], &[vec![0, 1], vec![0], vec![1]]).unwrap();

        assert_eq!(gradients, vec![2.0, 1.0, 1.0]);
        assert_eq!(runtime.input_value(0), Some(0.0));
        assert_eq!(runtime.input_value(1), Some(50.0));
        assert_eq!(runtime.eval_node(6).unwrap(), 40.0);
    }

    #[test]
    fn test_grouped_gradient_matches_scalar_at_coincident_max_ties() {
        let graph = coincident_max_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();

        let gradients = gradient_sums(&mut runtime, 8, &[vec![0]]).unwrap();

        assert!((gradients[0] - 1.0).abs() < 1e-8);
    }

    #[test]
    fn test_grouped_gradients_choose_kink_fallback_per_group() {
        let mut graph = coincident_max_graph();
        graph.nodes.insert(
            9,
            Node {
                id: 9,
                op: Op::Input,
                name: Some("smooth_input".to_string()),
            },
        );
        graph.nodes.insert(
            10,
            Node {
                id: 10,
                op: Op::Add { left: 9, right: 8 },
                name: Some("output".to_string()),
            },
        );
        graph.inputs.push(9);
        graph.outputs = vec![10];

        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();
        runtime.set_by_id(9, 5.0).unwrap();

        let gradients = gradient_sums(&mut runtime, 10, &[vec![9], vec![0]]).unwrap();

        assert_eq!(gradients[0], 1.0);
        assert!((gradients[1] - 1.0).abs() < 1e-8);
    }

    #[test]
    fn test_gradient_vs_numerical() {
        let graph = simple_arithmetic_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 5.0).unwrap();

        let analytical = gradient(&mut runtime, 2, 0).unwrap();
        let numerical = numerical_gradient(&mut runtime, 2, 0, 1e-6).unwrap();
        assert!((analytical - numerical).abs() < 1e-4);
    }

    #[test]
    fn test_numerical_gradient_restores_an_uncached_input() {
        let graph = simple_arithmetic_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 5.0).unwrap();

        let numerical = numerical_gradient(&mut runtime, 2, 0, 1e-6).unwrap();

        assert!((numerical - 2.0).abs() < 1e-6);
        assert_eq!(runtime.input_value(0), Some(5.0));
        assert_eq!(runtime.eval_node(2).unwrap(), 10.0);
    }

    #[test]
    fn test_gradient_uses_composed_right_derivative_at_a_max_kink() {
        let graph = coincident_max_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();

        let grad = gradient(&mut runtime, 3, 0).unwrap();
        assert_eq!(grad, 1.0);
    }

    #[test]
    fn test_gradient_uses_composed_right_derivative_at_a_min_kink() {
        let graph = minimum_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();

        let grad = gradient(&mut runtime, 2, 0).unwrap();
        assert_eq!(grad, 0.0);
    }

    #[test]
    fn test_gradient_survives_coincident_max_ties() {
        let graph = coincident_max_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();

        let analytical = gradient(&mut runtime, 8, 0).unwrap();
        let numerical = numerical_gradient(&mut runtime, 8, 0, 1e-6).unwrap();
        assert!((analytical - 1.0).abs() < 1e-8);
        assert!((analytical - numerical).abs() < 1e-6);
    }

    #[test]
    fn test_gradient_does_not_leak_through_limited_max_tie() {
        let graph = limited_max_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        runtime.set_by_id(0, 0.0).unwrap();

        let analytical = gradient(&mut runtime, 6, 0).unwrap();
        let numerical = numerical_gradient(&mut runtime, 6, 0, 1e-6).unwrap();
        assert_eq!(analytical, 0.0);
        assert_eq!(analytical, numerical);
    }

    #[test]
    fn test_gradient_bracket_tax() {
        let graph = tax_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        runtime.set_by_id(0, 5000.0).unwrap();
        let grad = gradient(&mut runtime, 1, 0).unwrap();
        assert_eq!(grad, 0.10);

        runtime.set_by_id(0, 25000.0).unwrap();
        let grad = gradient(&mut runtime, 1, 0).unwrap();
        assert_eq!(grad, 0.20);

        runtime.set_by_id(0, 50000.0).unwrap();
        let grad = gradient(&mut runtime, 1, 0).unwrap();
        assert_eq!(grad, 0.30);
    }

    #[test]
    fn test_gradient_bracket_tax_takes_right_derivative_at_zero_income() {
        let graph = tax_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        runtime.set_by_id(0, 0.0).unwrap();
        let grad = gradient(&mut runtime, 1, 0).unwrap();
        assert!((grad - 0.10).abs() < 1e-9, "grad at 0 = {grad}");
        assert_eq!(runtime.input_value(0), Some(0.0));
        assert_eq!(runtime.eval_node(1).unwrap(), 0.0);

        let grouped = gradient_sums(&mut runtime, 1, &[vec![0]]).unwrap();
        assert_eq!(grouped, vec![grad]);

        runtime.set_by_id(0, -5000.0).unwrap();
        let grad = gradient(&mut runtime, 1, 0).unwrap();
        assert_eq!(grad, 0.0);
    }

    #[test]
    fn test_gradient_bracket_tax_takes_right_derivative_at_a_threshold() {
        let graph = tax_graph();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);

        runtime.set_by_id(0, 10000.0).unwrap();
        let grad = gradient(&mut runtime, 1, 0).unwrap();
        assert!((grad - 0.20).abs() < 1e-9, "grad at 10k = {grad}");
    }

    /// A graph where the input fans out to two branches that recombine, so the
    /// gradient must sum both paths. `income` feeds the bracket tax (node 1) and
    /// a flat 3.8% surtax (node 3); the output (node 4) adds them. A backprop
    /// that follows only one edge out of the input gets the surtax or the bracket
    /// rate but not their sum — exactly the fan-out/chain-rule bug the numerical
    /// oracle catches.
    fn fanout_graph() -> Graph {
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
        nodes.insert(
            2,
            Node {
                id: 2,
                op: Op::Literal { value: 0.038 },
                name: Some("surtax_rate".to_string()),
            },
        );
        nodes.insert(
            3,
            Node {
                id: 3,
                op: Op::Mul { left: 0, right: 2 },
                name: Some("surtax".to_string()),
            },
        );
        nodes.insert(
            4,
            Node {
                id: 4,
                op: Op::Add { left: 1, right: 3 },
                name: Some("total".to_string()),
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
            outputs: vec![4],
            invariants: vec![],
        }
    }

    proptest::proptest! {
        /// Autodiff agrees with a central finite difference at any income away
        /// from a bracket edge. Bracket tax is piecewise linear, so within a
        /// bracket the analytical gradient is the exact slope and the central
        /// difference recovers it; a +/-$50 guard keeps the +/-$1 difference from
        /// straddling the 10k/40k kinks. This is the property version of the
        /// fixed-point `test_gradient_vs_numerical`, over the fan-out graph.
        #[test]
        fn autodiff_matches_numerical_on_fanout(income in 1.0f64..100_000.0) {
            proptest::prop_assume!(
                (income - 10_000.0).abs() > 50.0 && (income - 40_000.0).abs() > 50.0
            );
            let graph = fanout_graph();
            let mut runtime = Runtime::new(&graph, FilingStatus::Single);
            runtime.set_by_id(0, income).unwrap();

            let analytical = gradient(&mut runtime, 4, 0).unwrap();
            let numerical = numerical_gradient(&mut runtime, 4, 0, 1.0).unwrap();
            proptest::prop_assert!(
                (analytical - numerical).abs() < 1e-6,
                "income={income}: analytical={analytical} numerical={numerical}"
            );
        }
    }
}
