pub mod autodiff;
#[cfg(test)]
mod canonical_float;
pub mod eval;
pub mod exact;
pub mod graph;
mod operation_math;
mod operations;
pub mod primitives;
pub mod solver;
pub mod viz;

pub use autodiff::gradient;
pub use eval::{
    eval_batch, eval_batch_named, eval_named_scenario, BatchRowError, Runtime, Scenario,
    ScenarioResult,
};
pub use graph::{FilingStatus, Graph, Node, NodeId, Op, TableId};
pub use solver::solve;

#[cfg(feature = "python")]
mod python;

#[cfg(feature = "wasm")]
mod wasm;

#[cfg(test)]
mod exact_value_tests;
