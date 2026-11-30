# Private exact solver

The private solver works on a prepared exact graph snapshot. It is available
to crate tests and the opt-in source oracle. The QA WASM overlay uses it for
measurements. Existing Python, WASM, and Rust public solver entry points
continue to use their existing numerical policy.

A trial's finite binary64 candidate passes through the same canonical
shortest-decimal conversion used by the exact point evaluator. A trial writes
that rational to every axis in its group. Axes must be distinct input nodes.
The solver sums requested outputs in order, subtracts the exact target, and
uses exact residual comparisons for acceptance and bracketing. Targets and
tolerances may be exact ratios or canonicalized binary64 values. Private
tests exercise both strict and inclusive tolerance boundaries. Choosing a
public boundary, including zero tolerance, remains a compatibility decision.

Newton uses an exact planning tangent summed across the requested outputs.
Only candidate proposals use floating-point arithmetic. An unresolved
planning proof or unusable proposal may lead to bounded bisection. A
demanded domain error or resource refusal aborts. Repeated candidate bits
or a repeated canonical coordinate are progress failures. The two signed
zeros share the coordinate 0/1. When two evaluated candidates have opposing
exact residual signs and no representable candidate lies between them,
bracket exhaustion returns both endpoint observations. This is evidence
about the searched interval. Other roots can exist outside it.

Every success re-converts the original candidate bits and re-evaluates on
a fresh traversal over the same immutable snapshot. It returns the original
bits and the replayed exact residual, including the original sign bit for an
accepted negative zero. Future natural-return adapters also need replay
through natural-input preparation, which may change dependent carriers such
as Schedule SE wages. The private snapshot test does not establish that
public replay contract.

The solve owns one cumulative work meter capped by the exact runtime's
evaluation allowance. It charges solver input normalization, trial snapshot
copies and writes, value traversal, directional queries and probes, exact
arithmetic and comparisons, proposal conversion, and replay. Resource
limits for arithmetic widths and traversal depth still apply. Trial limits
are cumulative across proposal modes. Mandatory replay has its own count
and consumes work from the same allowance. An already accepted trial can
still fail if there is insufficient work to replay it.

Run the opt-in source oracle with
`TENFORTY_RUN_EXACT_SOLVER_ORACLE=1 uv run pytest tests/exact_solver_oracle_test.py`.
