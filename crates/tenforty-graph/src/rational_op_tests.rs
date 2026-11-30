use super::super::{BracketView, Definition, Tables, *};
use super::{corpus, Case, Classification, ExpectedError, GraphEncoding, Scalar as WireScalar};
use crate::operation_math::Scalar;
use num_bigint::BigInt;
use num_rational::BigRational;
use num_traits::{One, Zero as _};
use serde::{Deserialize, Deserializer};
use std::collections::{HashMap, HashSet};

/// Test arithmetic only. Check a bound after each primitive and avoid any
/// float conversion. The production exact type will need a pre-work budget.
#[derive(Clone, Debug, PartialEq, PartialOrd, Eq, Ord)]
struct Rational(BigRational);

impl Rational {
    fn from_wire(scalar: &WireScalar) -> Self {
        let numerator: BigInt = scalar.n.parse().unwrap();
        let denominator: BigInt = scalar.d.parse().unwrap();
        assert!(denominator > 0.into());
        Self(BigRational::new(numerator, denominator))
    }

    fn bounded(value: BigRational, id: NodeId) -> Result<Self, EvalError> {
        if value.numer().bits() > 256 || value.denom().bits() > 256 {
            return Err(EvalError::ResourceLimit(id));
        }
        Ok(Self(value))
    }
}

impl<'de> Deserialize<'de> for Rational {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Ok(Self::from_wire(&WireScalar::deserialize(deserializer)?))
    }
}

impl Scalar for Rational {
    fn safe_integer(&self) -> Option<i128> {
        use num_traits::ToPrimitive;
        self.0
            .is_integer()
            .then(|| self.0.numer().to_i128())
            .flatten()
    }
    fn zero() -> Self {
        Self(BigRational::zero())
    }

    fn one() -> Self {
        Self(BigRational::one())
    }

    fn half() -> Self {
        Self(BigRational::new(1.into(), 2.into()))
    }

    fn add(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Self::bounded(&self.0 + &other.0, site.node)
    }

    fn sub(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Self::bounded(&self.0 - &other.0, site.node)
    }

    fn mul(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Self::bounded(&self.0 * &other.0, site.node)
    }

    fn quotient(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        if other.0.is_zero() {
            return Err(EvalError::DivisionByZero(site.node));
        }
        Self::bounded(&self.0 / &other.0, site.node)
    }

    fn neg(&self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Self::bounded(-&self.0, site.node)
    }

    fn floor(&self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Self::bounded(self.0.floor(), site.node)
    }

    fn compare(
        &self,
        other: &Self,
        _: OperationSite<'_>,
    ) -> Result<Option<std::cmp::Ordering>, EvalError> {
        Ok(Some(self.cmp(other)))
    }

    fn is_finite(&self) -> bool {
        true
    }
}

#[derive(Clone, Deserialize)]
struct ExactBracket {
    threshold: Rational,
    rate: Rational,
}

impl BracketView<Rational> for ExactBracket {
    fn threshold(&self) -> Option<&Rational> {
        Some(&self.threshold)
    }

    fn rate(&self) -> &Rational {
        &self.rate
    }
}

#[derive(Deserialize)]
struct ExactTable {
    brackets: ByStatus<Vec<ExactBracket>>,
}

#[derive(Deserialize)]
struct ExactGraph {
    nodes: HashMap<NodeId, ExactNode>,
    #[serde(default)]
    tables: HashMap<TableId, ExactTable>,
    outputs: Vec<NodeId>,
}

impl Tables<Rational> for ExactGraph {
    type Bracket = ExactBracket;

    fn brackets(&self, status: FilingStatus, table: &TableId) -> Option<&[Self::Bracket]> {
        self.tables
            .get(table)
            .map(|table| table.brackets.get(status).as_slice())
    }
}

#[derive(Deserialize)]
struct ExactNode {
    name: Option<String>,
    op: ExactOp,
}

// Test-only decoding of the shared fixture, with no production scalar loader.
#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum ExactOp {
    Input,
    Fact {},
    Unimplemented {},
    Present {
        fact: NodeId,
    },
    Import {},
    Literal {
        value: Rational,
    },
    Add {
        left: NodeId,
        right: NodeId,
    },
    Sub {
        left: NodeId,
        right: NodeId,
    },
    Mul {
        left: NodeId,
        right: NodeId,
    },
    Div {
        left: NodeId,
        right: NodeId,
    },
    Max {
        left: NodeId,
        right: NodeId,
    },
    Min {
        left: NodeId,
        right: NodeId,
    },
    Neg {
        arg: NodeId,
    },
    Floor {
        arg: NodeId,
    },
    TaxTableQuantize {
        arg: NodeId,
        step: Rational,
        output_offset: Rational,
        mode: TaxTableQuantizeMode,
    },
    BracketTax {
        table: TableId,
        income: NodeId,
    },
    PhaseOut {
        base: Rational,
        threshold: Box<ByStatus<Rational>>,
        rate: Rational,
        agi: NodeId,
    },
    ByStatus {
        values: ByStatus<NodeId>,
    },
    IfPositive {
        cond: NodeId,
        then: NodeId,
        otherwise: NodeId,
    },
}

struct Interpreter<'g> {
    graph: &'g ExactGraph,
    status: FilingStatus,
    inputs: HashMap<NodeId, Rational>,
    values: HashMap<NodeId, Rational>,
    order: Vec<NodeId>,
    visiting: HashSet<NodeId>,
    seeds: HashMap<NodeId, Rational>,
    jets: HashMap<(NodeId, Mode), Result<Jet<Rational>, EvalError>>,
}

impl<'g> Interpreter<'g> {
    fn new(graph: &'g ExactGraph, case: &Case) -> Self {
        Self {
            graph,
            status: case.status,
            inputs: case
                .sets
                .iter()
                .map(|assignment| {
                    let id = graph
                        .nodes
                        .iter()
                        .find_map(|(&id, node)| {
                            (node.name.as_ref() == Some(&assignment.name)).then_some(id)
                        })
                        .unwrap();
                    (id, Rational::from_wire(assignment.value.as_ref().unwrap()))
                })
                .collect(),
            values: HashMap::new(),
            order: Vec::new(),
            visiting: HashSet::new(),
            seeds: HashMap::new(),
            jets: HashMap::new(),
        }
    }

    fn context(&self) -> Context<'g, ExactGraph> {
        Context {
            graph: self.graph,
            status: self.status,
        }
    }

    fn adjoints(&self, output: NodeId, mode: Mode) -> Result<HashMap<NodeId, Rational>, EvalError> {
        let mut adjoints = HashMap::from([(output, Rational::one())]);
        for &id in self.order.iter().rev() {
            let Some(adjoint) = adjoints
                .get(&id)
                .filter(|adjoint| **adjoint != Rational::zero())
                .cloned()
            else {
                continue;
            };
            let op = &self.graph.nodes[&id].op;
            dispatch!(
                ExactOp,
                op,
                partials(
                    OperationSite::unmetered(id),
                    self.context(),
                    mode,
                    |child| self.values[&child].clone(),
                    |child, partial: LocalPartial<Rational>| {
                        let accumulated = adjoints.entry(child).or_insert_with(Rational::zero);
                        *accumulated = partial.accumulate(id, &adjoint, accumulated)?;
                        Ok(())
                    }
                )
            )?;
        }
        Ok(adjoints)
    }
}

impl ValueResolver<Rational> for Interpreter<'_> {
    fn value(&mut self, id: NodeId) -> Result<Rational, EvalError> {
        if let Some(value) = self.values.get(&id) {
            return Ok(value.clone());
        }
        if !self.visiting.insert(id) {
            return Err(EvalError::CycleDetected(vec![id.to_string()]));
        }
        let result = match self.graph.nodes.get(&id) {
            Some(node) => dispatch!(
                ExactOp,
                &node.op,
                value(OperationSite::unmetered(id), self.context(), self)
            ),
            None => Err(EvalError::NodeNotFound(id)),
        };
        self.visiting.remove(&id);
        let result = result?;
        self.values.insert(id, result.clone());
        self.order.push(id);
        Ok(result)
    }

    fn input(&mut self, id: NodeId) -> Result<Rational, EvalError> {
        Ok(self.inputs.get(&id).cloned().unwrap_or_else(Rational::zero))
    }
    fn present(&self, id: NodeId) -> bool {
        self.inputs.contains_key(&id)
    }
}

impl DirectionResolver<Rational> for Interpreter<'_> {
    fn jet(&mut self, id: NodeId, mode: Mode) -> Result<Jet<Rational>, EvalError> {
        if let Some(jet) = self.jets.get(&(id, mode)) {
            return jet.clone();
        }
        let node = self
            .graph
            .nodes
            .get(&id)
            .ok_or(EvalError::NodeNotFound(id))?;
        let result = dispatch!(
            ExactOp,
            &node.op,
            direction(OperationSite::unmetered(id), self.context(), mode, self)
        )
        .and_then(|(value, Tangent(tangent))| {
            let tangent = match self.seeds.get(&id) {
                Some(seed) => tangent.add(seed, OperationSite::unmetered(id))?,
                None => tangent,
            };
            Ok((value, Tangent(tangent)))
        });
        self.jets.insert((id, mode), result.clone());
        result
    }

    fn input(&mut self, id: NodeId) -> Result<Rational, EvalError> {
        ValueResolver::input(self, id)
    }
    fn present(&self, id: NodeId) -> bool {
        self.inputs.contains_key(&id)
    }
}

fn check_error(error: EvalError, expected: &ExpectedError, case: &str) {
    super::assert_eval_error(error, expected, case);
}

#[test]
fn shared_operation_corpus_matches_independent_exact_expectations() {
    for case in corpus().cases {
        if matches!(case.graph_encoding, GraphEncoding::RawJson)
            || case
                .expected
                .error
                .as_ref()
                .is_some_and(|error| error.stage == "set")
        {
            continue;
        }
        let graph = serde_json::from_value::<ExactGraph>(case.graph.clone())
            .unwrap_or_else(|error| panic!("{}: {error}", case.id));
        let mut runtime = Interpreter::new(&graph, &case);
        let output = graph.outputs[0];
        let value = runtime.value(output);
        if let Some(error) = &case.expected.error {
            check_error(value.expect_err(&case.id), error, &case.id);
            continue;
        }
        assert_eq!(
            value.unwrap_or_else(|error| panic!("{}: {error}", case.id)),
            Rational::from_wire(&case.expected.value.as_ref().unwrap().value),
            "{} value",
            case.id,
        );
        for gradient in &case.expected.gradients {
            for (mode, expected) in [
                (Mode::Planning, Some(&gradient.reverse)),
                (Mode::True, gradient.smooth_true.as_ref()),
            ] {
                let Some(expected) = expected else { continue };
                let adjoints = runtime.adjoints(output, mode).unwrap();
                let sum = gradient.inputs.iter().fold(Rational::zero(), |sum, input| {
                    adjoints.get(input).map_or_else(
                        || sum.clone(),
                        |partial| sum.add(partial, OperationSite::unmetered(output)).unwrap(),
                    )
                });
                assert_eq!(
                    sum,
                    Rational::from_wire(&expected.value),
                    "{} {mode:?} adjoints",
                    case.id
                );
            }
        }
        for direction in &case.expected.directions {
            runtime.seeds.clear();
            runtime.jets.clear();
            for seed in &direction.seeds {
                let accumulated = runtime
                    .seeds
                    .entry(seed.input)
                    .or_insert_with(Rational::zero);
                *accumulated = accumulated
                    .add(
                        &Rational::from_wire(&seed.delta),
                        OperationSite::unmetered(seed.input),
                    )
                    .unwrap();
            }
            let op = &graph.nodes[&output].op;
            let boundary = dispatch!(
                ExactOp,
                op,
                boundary(
                    OperationSite::unmetered(output),
                    runtime.context(),
                    |child| runtime.values[&child].clone()
                )
            )
            .unwrap();
            match direction.classification {
                Classification::Smooth => assert_eq!(boundary, Boundary::Smooth, "{}", case.id),
                _ if matches!(op, ExactOp::IfPositive { .. }) => {
                    assert!(matches!(boundary, Boundary::Deferred(_)), "{}", case.id)
                }
                Classification::ContinuousTie => {
                    assert_eq!(boundary, Boundary::ContinuousTie, "{}", case.id)
                }
                Classification::Jump => assert_eq!(boundary, Boundary::Jump, "{}", case.id),
                Classification::Deferred => {
                    panic!("{}: only conditional boundaries defer", case.id)
                }
            }
            for (mode, expected) in [
                (Mode::True, &direction.r#true),
                (Mode::Planning, &direction.planning),
            ] {
                if expected.deferred.is_some() {
                    continue;
                }
                let actual = runtime.jet(output, mode);
                if let Some(error) = &expected.error {
                    check_error(actual.expect_err(&case.id), error, &case.id);
                } else {
                    let limit = Rational::from_wire(&expected.limit.as_ref().unwrap().value);
                    let tangent = Rational::from_wire(&expected.tangent.as_ref().unwrap().value);
                    assert_eq!(
                        actual.unwrap(),
                        (limit, Tangent(tangent)),
                        "{} {mode:?} jet",
                        case.id
                    );
                }
            }
        }
    }
}

#[test]
fn exact_thirds_cancel_in_values_tangents_and_adjoints() {
    let third = Rational(BigRational::new(1.into(), 3.into()));
    let seven = Rational(BigRational::from_integer(7.into()));
    let graph = ExactGraph {
        nodes: [
            (0, ExactOp::Input),
            (
                1,
                ExactOp::Literal {
                    value: third.clone(),
                },
            ),
            (2, ExactOp::Mul { left: 0, right: 1 }),
            (3, ExactOp::Add { left: 2, right: 2 }),
            (4, ExactOp::Add { left: 3, right: 2 }),
            (5, ExactOp::Sub { left: 0, right: 4 }),
            (
                6,
                ExactOp::Literal {
                    value: Rational::one(),
                },
            ),
            (
                7,
                ExactOp::IfPositive {
                    cond: 5,
                    then: 6,
                    otherwise: 5,
                },
            ),
        ]
        .into_iter()
        .map(|(id, op)| (id, ExactNode { name: None, op }))
        .collect(),
        tables: HashMap::new(),
        outputs: vec![7],
    };
    // Three copies of x/3 equal x. The false branch is selected and the
    // three partials sum to one before subtracting the direct partial of x.
    let mut runtime = Interpreter {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: HashMap::from([(0, seven.clone())]),
        values: HashMap::new(),
        order: Vec::new(),
        visiting: HashSet::new(),
        seeds: HashMap::from([(0, seven)]),
        jets: HashMap::new(),
    };
    assert_eq!(runtime.value(7).unwrap(), Rational::zero());
    assert_eq!(
        runtime.jet(7, Mode::True).unwrap(),
        (Rational::zero(), Tangent(Rational::zero()))
    );
    assert_eq!(
        runtime.adjoints(7, Mode::Planning).unwrap()[&0],
        Rational::zero()
    );
    assert!(!runtime.values.contains_key(&6));
}

#[test]
fn a_speculative_exact_arithmetic_limit_remains_fatal() {
    let corpus = corpus();
    let case = corpus
        .cases
        .iter()
        .find(|case| case.id == "planning-domain-error-probe")
        .unwrap();
    let mut graph = serde_json::from_value::<ExactGraph>(case.graph.clone()).unwrap();
    graph.nodes.get_mut(&2).unwrap().op = ExactOp::Mul { left: 4, right: 4 };
    graph.nodes.insert(
        4,
        ExactNode {
            name: None,
            op: ExactOp::Literal {
                value: Rational(BigRational::from_integer(BigInt::from(1) << 200)),
            },
        },
    );
    let mut runtime = Interpreter::new(&graph, case);
    let output = graph.outputs[0];
    runtime.seeds.insert(0, Rational::one());
    assert_eq!(runtime.value(output).unwrap(), Rational::zero());
    assert_eq!(
        runtime.jet(output, Mode::True).unwrap(),
        (Rational::zero(), Tangent(Rational::zero()))
    );
    assert!(matches!(
        runtime.jet(output, Mode::Planning),
        Err(EvalError::ResourceLimit(2))
    ));
    assert!(!runtime.values.contains_key(&2));
    assert!(!runtime.values.contains_key(&4));
}
