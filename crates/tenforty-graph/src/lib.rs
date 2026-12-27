pub mod autodiff;
#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
mod canonical_float;
#[cfg(any(test, feature = "python"))]
mod decisions;
pub mod eval;
pub mod exact;
#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
mod exact_graph;
mod exact_limits;
#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
mod exact_number;
#[cfg(any(
    test,
    feature = "python",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
mod exact_runtime;
pub mod fact;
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

#[cfg(any(feature = "python", feature = "wasm"))]
mod exact_point;
#[cfg(feature = "python")]
mod python;
#[cfg(feature = "python")]
mod python_exact;

#[cfg(feature = "wasm")]
mod wasm;

#[cfg(any(test, feature = "python"))]
mod shipped;

#[cfg(any(test, feature = "python"))]
mod fact_manifest;

#[cfg(any(test, feature = "python"))]
mod shadow_prep;

#[cfg(test)]
mod exact_value_tests;

#[cfg(test)]
mod exact_graph_index_tests;

#[cfg(test)]
mod graph_name_index_tests;

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
mod qa_alloc;

#[cfg(test)]
mod structured_error_tests;

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
mod structured_error;

#[cfg(feature = "wasm")]
mod structured_error_wasm;
