# Independent exact-value oracle

`fraction_oracle.py` is a test-only implementation using Python integers and
`Fraction`; it does not import tenforty or derive expectations from either
backend. The graph evaluator and the exact binary64 decimal conversion oracle
are independent implementations. They consume the frozen synthetic expectations
in `op-corpus/v2.json` rather than changing that corpus. The shortest-decimal
oracle enumerates integer decimal candidates in exact binary64 midpoint
intervals, choosing shortest, then closest, then even coefficient. The decimal
tie witness and its independently derived arithmetic are preserved in
`~/.local/state/tenforty/reviews/2026-11-30-yxun4-oracle-plan.txt`.

`fraction_oracle_test.py` checks all 95 corpus values/errors, all declared
value-cache exclusions, 16-operation inventory, ratio validation, signed zero,
adjacent binary64 values, finite extremes and the exact-distance tie. The
framing tests reject missing, duplicated, unexpected or malformed JSONL replies.
Run these without the runtime integration:

```sh
uv run pytest tests/fraction_oracle_test.py tests/fraction_oracle_protocol_test.py -q
```

The separate `exact_fraction_oracle_test.py` is explicitly opt-in because its
endpoint is a crate-private ignored Rust test; skipping it does not validate the
exact runtime. After the .4 endpoint is present, run:

```sh
TENFORTY_RUN_EXACT_ORACLE=1 uv run pytest tests/exact_fraction_oracle_test.py -q
```

The bridge invokes `cargo test -p tenforty-graph --lib
exact_runtime::oracle::jsonl -- --ignored --exact` and exchanges separate
request/response JSONL files via `TENFORTY_EXACT_ORACLE_IN` and
`TENFORTY_EXACT_ORACLE_OUT`. Set `TENFORTY_EXACT_ORACLE_ROOT` to the runtime checkout to test a separate
worktree without modifying it; the default is this checkout. Each input carries
an ID and each output must
return exactly one matching ID. The tests cover corpus values, error identities,
cache and request laziness, exact graph serialization, binary64 decimal ingress,
threshold branches, signed quantizer boundaries, and bounded load/set/eval
failures. They do not claim validation of exact derivatives, public Python or
WASM adapters, solver acceptance, a production general resource model, or tax
law: these synthetic values are arithmetic examples. Exact direction and
adjoint contracts belong to .5, and public/solver boundaries belong to .6.
