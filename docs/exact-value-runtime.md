# Internal exact value runtime

The graph crate has an internal exact value lane for tests and measurements.
It shares graph structure, value traversal, and operation definitions with the
f64 runtime. Python and the default WASM build use the existing f64 lane.
The [internal exact directional runtime](exact-directional-runtime.md) uses
the same point evaluation and arithmetic.

The exact loader reads schema version 2 integer strings into reduced
rationals with a positive denominator. It serializes the exact rationals back
to schema version 2, including zero as `{"n":"0","d":"1"}` and the last
unbounded bracket threshold as `null`. The f64 loader still projects source
rationals to binary64. Its serializer writes the dyadic values in memory.

The Haskell graph compiler and exact loader require a nonnegative
`PhaseOut` base. At or below the applicable threshold the result is the
base. Above the threshold it is `max(0, base - (income - threshold) * rate)`.
The exact loader reports `invalid_phase_out` at the node's `base` field
even if evaluation would skip that node. The legacy f64 raw graph API
still accepts signed bases and retains its existing behavior.

## Limits and accounting

The limits below are provisional engineering defaults. Test requests can set
tighter limits. Every configured value width must have room for the denominator
of canonical zero.

| Limit | Default | Where it applies |
| --- | ---: | --- |
| Graph bytes | 16 MiB | Source text before deserialization |
| Integer digits | 1,234 | Each wire numerator and denominator, excluding the sign |
| Value bits | 4,096 | Raw numerator and denominator before normalization, then each reduced result |
| Intermediate bits | 8,193 | Predicted intermediate integer widths in arithmetic and comparisons |
| Decimal exponent magnitude | 4,096 | Float ingress before expanding powers of ten |
| Work per load | 2³⁴ | Parsing and normalization for all graph scalars |
| Work per setter | 2³¹ | Parsing or decimal expansion and normalization |
| Work per evaluation | 2³² | Resolver requests, arithmetic, and comparisons across all requested outputs |
| Active dependency depth | 512 | Evaluation before descending to another uncached node |

Each evaluation resolver request charges one unit, including cache hits.
An operation that predicts a largest intermediate width of `B` bits charges
`8 * (B + 1) * (ceil(B / 64) + 1)^2` before arithmetic. The formula uses
checked integers. These units define deterministic policy accounting.
The value, intermediate and depth limits provide additional bounds.

For addition and subtraction, the estimate includes the two cross-products,
one carry bit for their sum, and the denominator product. Multiplication and
division estimate their numerator and denominator products. Comparisons
charge before exact ratio comparison, including equality, active branch
selection, and min/max. Unary operations charge using their operand size and
any extra result bit they require. After an arithmetic operation, the reduced
result must fit the value limit. A conservative intermediate estimate can
reject a calculation whose reduced result would fit.

Graph loading and input setting use lexical digit and raw value width limits
instead of the arithmetic intermediate cap. Input processing charges for
numeric parsing or power-of-ten expansion before that work, then checks actual
operand widths and charges for normalization before GCD. A ratio with an
oversized raw numerator or denominator fails even if it would reduce to a
small value. The graph's limits also govern each runtime created from that
graph, including any named setters and evaluation sessions.

A finite f64 input enters as the canonical shortest round-trip decimal.
Among equally short candidates, choose the decimal closest to the exact
dyadic input, breaking an exact distance tie by an even coefficient.
The pinned Rust formatter supplies decimal parts. The bounded ingress code
expands the exponent and normalizes the rational. Ingress rejects infinities
and NaNs and maps either sign of float zero to 0/1. An explicit ratio bypasses
the float conversion and must use valid wire integer strings.

The internal output conversion uses round-to-nearest, ties-to-even and reports
`float_overflow` if the rounded result is nonfinite. It charges for the
value width plus 1,076 bits of alignment before conversion. Like ingress,
output conversion uses its own pre-work estimate instead of the arithmetic
intermediate limit. Exact rational serialization preserves nonterminating
values such as 1/3.

## Error and cache behavior

Loading has its own meter. Wire scalar failures carry the node and field,
or the table, status, bracket index, and field for a shared table parameter.
A graph-level byte or syntax error has no node to label. A setter resolves the
name first and commits the new input only after successful conversion. One
evaluation session covers all requested outputs and memoizes their exact point
values. Every new query or retry starts with a fresh memo and meter. A failed
session cannot contribute cached partial progress to a retry.

Exact point evaluation uses a bounded stack of pending node requests.
A selected branch keeps its parent active until the child finishes. Cache
hits consume a request charge and need no additional active frame.

A lazy conditional or status branch resolves only the selected value. Active
domain errors remain typed. Exhaustion reports `ResourceLimit(node)` at the
request or arithmetic operation that could not continue. A depleted meter
can refuse the divisor comparison before it can report division by zero.
Exact evaluation
does not reduce precision on resource failure.

## Verification and measurement

Run the independent Python Fraction oracle and the Rust JSONL bridge with
`TENFORTY_RUN_EXACT_ORACLE=1 uv run pytest tests/exact_fraction_oracle_test.py`.
The bridge is an ignored Rust unit test with JSONL input and output files.
The core Rust tests also exercise exact source round trips, budget cases and
nearest-even approximate output.

The ignored unit test `exact_runtime::benchmark::native` measures the legacy
and exact lanes in release using one resolved graph. Set
`TENFORTY_EXACT_BENCH_GRAPH`, `TENFORTY_EXACT_BENCH_OUT`, and optionally
`TENFORTY_EXACT_BENCH_REPS`. The explicit WASM QA build feature
`exact-runtime-qa` exposes the same measurement driver for Chromium. The
default WASM build excludes this export. The driver measures cold graph
loads, warm named-input returns and serial batches. Allocation bytes are
the sum of requested allocation and resize sizes in a separate sample.
Work and peak cached value width are captured outside the timing loops.
