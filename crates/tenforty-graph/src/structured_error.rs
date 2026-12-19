//! Internal structured failure records, raised in Python as tenforty.errors classes.
use crate::eval::EvalError;
#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
use crate::exact_graph::LoadError;
use crate::graph::{GraphError, NodeId};
#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
use crate::operations::certified::DirectionError;
use serde::Serialize;
use serde_json::{json, Map, Value};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ErrorCategory {
    Input,
    Domain,
    Resource,
    Directional,
    Solver,
    Internal,
}

// The browser build constructs only its own stages; the shared vocabulary stays whole.
#[cfg_attr(
    all(feature = "wasm", not(feature = "python"), not(test)),
    allow(dead_code)
)]
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ErrorStage {
    Load,
    Set,
    Prepare,
    Point,
    Directional,
    Invariant,
    Solve,
    Replay,
    Output,
    Internal,
}

impl ErrorStage {
    #[cfg_attr(
        all(feature = "wasm", not(feature = "python"), not(test)),
        allow(dead_code)
    )]
    pub(crate) fn from_name(name: &str) -> Option<Self> {
        match name {
            "load" => Some(Self::Load),
            "set" => Some(Self::Set),
            "prepare" => Some(Self::Prepare),
            "point" => Some(Self::Point),
            "directional" => Some(Self::Directional),
            "invariant" => Some(Self::Invariant),
            "solve" => Some(Self::Solve),
            "replay" => Some(Self::Replay),
            "output" => Some(Self::Output),
            "internal" => Some(Self::Internal),
            _ => None,
        }
    }
}

macro_rules! error_kinds {
    ($( $variant:ident => ($code:literal, $category:ident) ),+ $(,)?) => {
        #[derive(Clone, Copy, Debug, PartialEq, Eq)]
        pub(crate) enum ErrorKind { $( $variant ),+ }
        impl ErrorKind {
            pub(crate) fn code(self) -> &'static str { match self { $( Self::$variant => $code ),+ } }
            pub(crate) fn category(self) -> ErrorCategory { match self { $( Self::$variant => ErrorCategory::$category ),+ } }
            pub(crate) fn from_code(code: &str) -> Option<Self> { match code { $( $code => Some(Self::$variant), )+ _ => None } }
        }
    };
}
error_kinds! {
    InvalidJson => ("invalid_json", Input), SchemaVersion => ("schema_version", Input),
    UnknownVariant => ("unknown_variant", Input), InvalidScalar => ("invalid_scalar", Input),
    InvalidLimits => ("invalid_limits", Input), InvalidQuantizer => ("invalid_quantizer", Input),
    InvalidPhaseOut => ("invalid_phase_out", Input), InvalidThreshold => ("invalid_threshold", Input),
    UnknownInput => ("unknown_input", Input), NodeNameNotFound => ("node_name_not_found", Input),
    NodeNotFound => ("node_not_found", Input), TableNotFound => ("table_not_found", Input),
    NonfiniteInput => ("nonfinite_input", Input), InvalidConfig => ("invalid_config", Input),
    InvalidSeed => ("invalid_seed", Input), InvalidAxis => ("invalid_axis", Input),
    PlanningNeedsOwner => ("planning_needs_owner", Input),
    DuplicateAxis => ("duplicate_axis", Input), NoSuchInput => ("no_such_input", Input),
    RequiredFact => ("required_fact", Input), InvariantFailed => ("invariant_failed", Input),
    FactValueDomain => ("fact_value_domain", Input), StubWrite => ("stub_write", Input),
    UnknownInvariant => ("unknown_invariant", Input), NonWritableNode => ("non_writable_node", Input),
    DiscreteAxis => ("discrete_axis", Input), FloatOverflow => ("float_overflow", Domain),
    DivisionByZero => ("division_by_zero", Domain), Cycle => ("cycle", Domain),
    InvariantIntegerDomain => ("invariant_integer_domain", Domain), ResourceLimit => ("resource_limit", Resource),
    UnresolvedSide => ("unresolved_side", Directional), UnresolvedLimit => ("unresolved_limit", Directional),
    NoBracket => ("no_bracket", Solver), NoProgress => ("no_progress", Solver),
    IterationLimit => ("iteration_limit", Solver), BracketExhausted => ("bracket_exhausted", Solver),
    ReplayMismatch => ("replay_mismatch", Solver), InternalError => ("internal_error", Internal),
}

#[derive(Clone, Debug)]
pub(crate) struct StructuredError {
    pub kind: ErrorKind,
    pub stage: ErrorStage,
    pub node: Option<NodeId>,
    pub operand: Option<NodeId>,
    pub name: Option<String>,
    pub field: Option<String>,
    pub row: Option<usize>,
    pub identifier: Option<String>,
    pub details: Map<String, Value>,
    pub message: String,
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
#[derive(Debug)]
pub(crate) struct UnhandledNativeKind(pub &'static str);

impl StructuredError {
    pub(crate) fn new(kind: ErrorKind, stage: ErrorStage, message: String) -> Self {
        Self {
            kind,
            stage,
            node: None,
            operand: None,
            name: None,
            field: None,
            row: None,
            identifier: None,
            details: Map::new(),
            message,
        }
    }
    pub(crate) fn code(&self) -> &'static str {
        self.kind.code()
    }
    pub(crate) fn category(&self) -> ErrorCategory {
        self.kind.category()
    }
    pub(crate) fn as_record(&self) -> Value {
        json!({
            "category": self.category(), "code": self.code(), "stage": self.stage,
            "node": self.node, "operand": self.operand, "name": self.name,
            "field": self.field, "row": self.row, "identifier": self.identifier,
            "details": self.details, "message": self.message,
        })
    }
    /// Preserve i128 comparisons on every consumer, including JavaScript.
    pub(crate) fn set_invariant_comparison(&mut self, left: i128, right: i128, op: &str) {
        self.details.insert("left".into(), json!(left.to_string()));
        self.details
            .insert("right".into(), json!(right.to_string()));
        self.details.insert("op".into(), json!(op));
    }
    #[cfg(any(
        test,
        feature = "python",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub(crate) fn shape_limit() -> Self {
        Self::new(
            ErrorKind::ResourceLimit,
            ErrorStage::Directional,
            "The directional work limit was exceeded.".into(),
        )
    }
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub(crate) fn from_load(error: LoadError) -> Result<Self, UnhandledNativeKind> {
        let kind = match error.kind {
            "invalid_json" | "schema_version" | "unknown_variant" | "invalid_scalar"
            | "invalid_limits" | "invalid_quantizer" | "invalid_phase_out"
            | "invalid_threshold" | "resource_limit" => {
                ErrorKind::from_code(error.kind).expect("load kind is in the known error table")
            }
            other => return Err(UnhandledNativeKind(other)),
        };
        let mut result = Self::new(
            kind,
            ErrorStage::Load,
            format!("Graph load failed: {}", error.kind),
        );
        result.node = error.node;
        result.name = error.name;
        result.field = error.field.map(str::to_owned);
        if let Some(status) = error.status {
            result.details.insert("status".into(), json!(status));
        }
        if let Some(bracket) = error.bracket {
            result.details.insert("bracket".into(), json!(bracket));
        }
        Ok(result)
    }
    #[cfg(any(test, feature = "python", feature = "wasm"))]
    /// Type a float-solver failure. Evaluation failures keep their own kind
    /// (at the solve stage, or the invariant stage for an invariant failure).
    /// The float solver never proves an opposite-sign bracket before its
    /// bisection collapses, so a collapse is `no_progress`, not the certified
    /// `bracket_exhausted` the exact solver reports.
    pub(crate) fn from_solve(error: crate::solver::SolveError) -> Self {
        use crate::solver::SolveError;
        const STEPPED: &str = " If the output is rounded or read from a table (the \
            federal Tax Table below $100,000 of taxable income, or a state's \
            whole-dollar rounding), the target may fall between two steps that no \
            input reaches exactly. Making this solve exact is tracked as \
            tenforty-s48h.79.";
        let (kind, message) = match error {
            SolveError::Eval(error) => return Self::from_eval(ErrorStage::Solve, error),
            SolveError::NoConvergence(iterations) => (
                ErrorKind::IterationLimit,
                format!(
                    "The solver did not reach the target within {iterations} iterations.{STEPPED}"
                ),
            ),
            SolveError::ZeroGradient | SolveError::RepeatedIterate => (
                ErrorKind::NoProgress,
                format!(
                    "The solver stopped making progress before reaching the target: {}.{STEPPED}",
                    match error {
                        SolveError::ZeroGradient => "the output did not change with the input",
                        _ => "it returned to an input it had already tried",
                    }
                ),
            ),
            SolveError::UnattainableTarget => (
                ErrorKind::NoProgress,
                format!(
                    "The solver's search interval collapsed without reaching the target.{STEPPED}"
                ),
            ),
        };
        Self::new(kind, ErrorStage::Solve, message)
    }
    pub(crate) fn from_eval(stage: ErrorStage, error: EvalError) -> Self {
        let message = error.to_string();
        let fact = match &error {
            EvalError::RequiredFact(name) => Some((ErrorKind::RequiredFact, name.clone())),
            EvalError::NonWritableNode(name) => Some((ErrorKind::NonWritableNode, name.clone())),
            EvalError::DiscreteAxis(name) => Some((ErrorKind::DiscreteAxis, name.clone())),
            EvalError::StubWrite { name, .. } => Some((ErrorKind::StubWrite, name.clone())),
            EvalError::FactValueDomain { name, .. } => {
                Some((ErrorKind::FactValueDomain, name.clone()))
            }
            EvalError::UnknownInvariant(id) => Some((ErrorKind::UnknownInvariant, id.clone())),
            EvalError::InvariantFailed { id, .. } => Some((ErrorKind::InvariantFailed, id.clone())),
            EvalError::InvariantIntegerDomain { id, .. } => {
                Some((ErrorKind::InvariantIntegerDomain, id.clone()))
            }
            EvalError::InvariantResourceLimit(id) => Some((ErrorKind::ResourceLimit, id.clone())),
            _ => None,
        };
        if let Some((kind, identifier)) = fact {
            let invariant = matches!(
                &error,
                EvalError::UnknownInvariant(_)
                    | EvalError::InvariantFailed { .. }
                    | EvalError::InvariantIntegerDomain { .. }
                    | EvalError::InvariantResourceLimit(_)
            );
            let mut result = Self::new(
                kind,
                if invariant {
                    ErrorStage::Invariant
                } else {
                    stage
                },
                message,
            );
            result.identifier = Some(identifier);
            match error {
                EvalError::StubWrite { name, bead } => {
                    result.name = Some(name);
                    result.details.insert("bead".into(), json!(bead));
                }
                EvalError::FactValueDomain { name, domain } => {
                    result.name = Some(name);
                    result.details.insert("unit".into(), json!(domain));
                }
                EvalError::RequiredFact(name)
                | EvalError::NonWritableNode(name)
                | EvalError::DiscreteAxis(name) => result.name = Some(name),
                EvalError::InvariantFailed {
                    left, right, op, ..
                } => {
                    use crate::fact::ComparisonOp;
                    result.set_invariant_comparison(
                        left,
                        right,
                        match op {
                            ComparisonOp::Le => "le",
                            ComparisonOp::Lt => "lt",
                            ComparisonOp::Eq => "eq",
                        },
                    );
                }
                EvalError::InvariantIntegerDomain { node, .. } => result.node = node,
                _ => {}
            }
            return result;
        }
        let (kind, node, name, cycle) = match error {
            EvalError::RequiredFact(_)
            | EvalError::NonWritableNode(_)
            | EvalError::DiscreteAxis(_)
            | EvalError::StubWrite { .. }
            | EvalError::FactValueDomain { .. }
            | EvalError::UnknownInvariant(_)
            | EvalError::InvariantFailed { .. }
            | EvalError::InvariantIntegerDomain { .. }
            | EvalError::InvariantResourceLimit(_) => unreachable!("fact errors handled above"),
            EvalError::InputNotSet(name) => (ErrorKind::UnknownInput, None, Some(name), None),
            EvalError::NonFiniteInput { name, .. } => {
                (ErrorKind::NonfiniteInput, None, Some(name), None)
            }
            EvalError::NodeNotFound(node) | EvalError::Graph(GraphError::NodeNotFound(node)) => {
                (ErrorKind::NodeNotFound, Some(node), None, None)
            }
            EvalError::NodeNameNotFound(name) => {
                (ErrorKind::NodeNameNotFound, None, Some(name), None)
            }
            EvalError::TableNotFound(name) => (ErrorKind::TableNotFound, None, Some(name), None),
            EvalError::DivisionByZero(node) => (ErrorKind::DivisionByZero, Some(node), None, None),
            EvalError::ResourceLimit(node) => (ErrorKind::ResourceLimit, Some(node), None, None),
            EvalError::CycleDetected(path) | EvalError::Graph(GraphError::CycleDetected(path)) => {
                (ErrorKind::Cycle, None, None, Some(path))
            }
            EvalError::Graph(GraphError::InvalidTaxTableQuantize(node)) => {
                (ErrorKind::InvalidQuantizer, Some(node), None, None)
            }
        };
        let mut result = Self::new(kind, stage, message);
        result.node = node;
        result.name = name;
        if let Some(path) = cycle {
            result.details.insert("cycle".into(), json!(path));
        }
        result
    }
    #[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
    pub(crate) fn from_direction(error: DirectionError) -> Self {
        let message = error.to_string();
        match error {
            DirectionError::Evaluation(error) => Self::from_eval(ErrorStage::Directional, error),
            DirectionError::UnresolvedSide { node, operand } => {
                let mut result =
                    Self::new(ErrorKind::UnresolvedSide, ErrorStage::Directional, message);
                result.node = Some(node);
                result.operand = Some(operand);
                result
            }
            DirectionError::UnresolvedLimit { node, operand } => {
                let mut result =
                    Self::new(ErrorKind::UnresolvedLimit, ErrorStage::Directional, message);
                result.node = Some(node);
                result.operand = Some(operand);
                result
            }
            DirectionError::InvalidSeed(node) => {
                let mut result =
                    Self::new(ErrorKind::InvalidSeed, ErrorStage::Directional, message);
                result.node = Some(node);
                result
            }
        }
    }
}

/// QA witness for per-row selection; global preflight remains a separate stage.
#[cfg(test)]
pub(crate) struct StructuredRowError {
    pub row: usize,
    pub error: StructuredError,
}

#[cfg(test)]
pub(crate) fn earliest_row(
    errors: impl IntoIterator<Item = StructuredRowError>,
) -> Option<StructuredError> {
    errors
        .into_iter()
        .min_by_key(|failure| failure.row)
        .map(|failure| {
            let mut error = failure.error;
            error.row = Some(failure.row);
            error
        })
}
