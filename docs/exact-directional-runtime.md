# Internal exact directional runtime

A directional query increments the input IDs in a group together as a
positive scalar tends to zero. Repeating an ID increases its increment.
For each requested output the runtime computes its point value, its exact
right limit, and the derivative relative to that limit when the derivative is
known. The point and limit can differ at a jump. A tangent-only query can
use reverse accumulation on strictly smooth paths.

The planning tangent propagates surrogate motions anchored at the true
right limits. For example, a tax-table quantizer passes the input's planning
tangent through a step, while its true tangent is zero on the selected
side. A floor has zero tangent in both modes. At tied extrema, planning
compares the planning tangents and the true evaluation follows the certified
side behavior. A planning tangent describes the surrogate slope and may
differ from the exact derivative.

The side certificate records whether a value is constant, strictly above
its limit, strictly below its limit, or has unknown motion. Exact derivative
and affinity are separate facts. For example, a square at zero has a positive
side and a zero derivative, and is nonaffine. When evaluation needs an
unproved side or limit it returns a typed refusal with the responsible node and
operand. A result whose limit is known may retain unknown motion or an absent
derivative.

Point evaluation shares a cache across requested outputs. True and planning
caches are separate and shared across outputs within each input group.
Planning reads true certificates and descends only to children for further
planning work. A speculative equal-limit branch probe requires a true
constant guard. Division by zero or an unresolved side or limit rolls back
entries created by the declined probe. Resource exhaustion aborts the whole
query, and probe work remains charged even after rollback.

True and planning demands use a bounded stack of pending operations. A
planning miss obtains its true certificate before it enters the active
planning stack. Ordered operand slots retain each completed demand until
the shared arithmetic runs. Probe continuations own their cache checkpoints
until the optional work completes or unwinds.

The [exact value work policy](exact-value-runtime.md#limits-and-accounting)
also governs directional arithmetic and resolver work. One meter covers all
groups and outputs, including point work and planning probes. The runtime
charges for query shape before allocating group and result records, and a
shape refusal has no associated node. A failed grouped query returns no
partial matrix.

## Verification and measurement

The directional runtime is crate-private. Unit tests reach it through the
test-only JSONL bridge. The default native and WASM interfaces use their f64
implementation. Run the independent rational witnesses with
`TENFORTY_RUN_EXACT_DIRECTIONAL_ORACLE=1 uv run pytest tests/exact_directional_oracle_test.py tests/exact_directional_witnesses_test.py`.
Shipped-graph fixture coverage records resolved tangents, refusals, unknown
motion, and jumps for a fixed input inventory. It measures coverage on that
inventory. Independent expected values come from the rational witnesses.

The ignored release test `exact_runtime::directional_benchmark::native` and
the `exact-runtime-qa` WASM export `exact_directional_benchmark` measure
selected shipped fixtures. The native test takes
`TENFORTY_EXACT_BENCH_GRAPH`, `TENFORTY_EXACT_BENCH_OUT`, optionally
`TENFORTY_EXACT_BENCH_REPS`, and `TENFORTY_EXACT_BENCH_EXACT_FIRST=1` to
reverse the order of the timed lanes. The WASM export takes the graph source,
repetition count, and an exact-first boolean.

Each timed sample includes input setting and the directional query. Graph
loading occurs before timing. The paired legacy comparison composes f64
jets in the same mode. The public gradient comparison uses a separate
planning-only baseline. The benchmark reports outcomes alongside timings.
The cached-width statistic samples retained records at completed group
boundaries. Temporary arithmetic and rolled-back probe entries can exceed
that statistic.
