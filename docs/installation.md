# Installation

```sh
pip install tenforty
```

Python 3.10–3.15 is supported on Linux, macOS and Windows.

## Prebuilt wheels and building from source

`pip install tenforty` uses a prebuilt wheel where one matches your platform:
CPython 3.10–3.15 on Linux x86_64 and aarch64 (glibc 2.28+ and musl), on
macOS arm64 and x86_64, and on Windows x86_64 (graph only).
Elsewhere it builds from the source distribution, and that build needs a
[Rust toolchain](https://rustup.rs) as well as a C++ compiler, because the graph
backend is compiled from Rust. Without Rust the build stops and explains why;
it does not install a package that lacks the graph backend.

Requiring Rust for a source build is an intermediate measure. The long-term
answer is a prebuilt wheel for every platform, so that building from source is
only the fallback for platforms without one.

To build the legacy OTS-only package instead, without Rust, set
`TENFORTY_WITHOUT_GRAPH=1`:

```sh
TENFORTY_WITHOUT_GRAPH=1 pip install tenforty
```

That package has no graph backend: `backend="ots"` works, and any return routed
to the graph backend raises an error instead of falling back to OTS.

## Windows

**On Windows, tenforty has the graph backend only.** OTS crashes when built
for Windows, so Windows wheels leave it out; the
[Windows build research](windows-build-research.md) has the details. The Colab
notebook, or WSL, runs both backends.

A call that names no backend follows `backend="auto"` on Windows: supported
2024–2025 federal-only returns and in-scope state returns compute on graph
without a backend argument.

- **What computes:** the returns that `backend="auto"` routes to graph on
  other platforms (see
  [Which backend computes your return](backends.md#which-backend-computes-your-return)).
  Graph scope, supported inputs and required state facts apply on Windows too;
  an explicit `backend="graph"` outside validated state scope requires
  `allow_unvalidated=True`.
- **What refuses:** a valid route needing OTS raises `BackendUnavailableError`
  before computing, under every `on_error` policy. Examples include 2018–2023
  returns, OTS-state returns that `auto` keeps on OTS, an explicit `backend="ots"`
  for a supported OTS return, and `tenforty.core.evaluate_form`.
  Routing refusals happen first: Michigan returns on OTS and an explicit
  `backend="ots"` for Illinois raise `UnsupportedReturnError`, as does an
  explicit graph request outside validated state scope without opt-in.
  Required-fact and unsupported-input checks can raise `UnsupportedInputError`
  too.
- **The README examples** all run on Windows, because they are 2025 returns
  that are federal-only or in a validated state. Of the
  [further examples](examples.md), the federal-tax-over-time plot spans
  2018–2025 and needs OTS, and the explicit `backend="ots"` comparison in
  [Backends](backends.md#choosing-a-backend-explicitly) needs an install with OTS.

## Graph-only installations

When the compiled OTS extension is absent (a `TENFORTY_GRAPH_ONLY=1` build,
including Windows builds), omitting `backend` uses `"auto"`. A bare call such as
`tenforty.evaluate_return(year=2025, w2_income=75_000)` computes on graph without
an extra backend argument. This applies to `evaluate_return`, `evaluate_returns`
and `tenforty.backends.get_backend`.

The same graph scope, input restrictions and required state facts apply as for
an explicit `backend="auto"`. A valid route needing unavailable OTS raises
`BackendUnavailableError`; routing/input refusals can occur first. Explicit
backends keep their meaning, including an explicit `backend="ots"`. Installs
with OTS retain the OTS default. The same bare call, where both installs
support it, computes on OTS on a full install and graph on a graph-only install,
so results can differ between platforms wherever the engines differ; see
[Migrating between backends](migrating-to-graph-default.md).

## Developing tenforty

To work on tenforty itself, see the [Development Guide](develop.md).
