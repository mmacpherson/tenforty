# tenforty — Contributor & Agent Guide

Guidance for anyone working in this repo, human or AI coding agent. This is the
canonical guide; `CLAUDE.md` is a symlink to this file so tool-specific loaders
pick up the same content. It follows the [AGENTS.md](https://agents.md) convention.

For public API design, tax changes, tests and user docs, follow the [contributor standards](docs/contributor-standards.md).

## Working in this repo

- **`main` is protected** — changes land through a pull request, not direct pushes.
- **Branch for each change**, and keep PRs focused.
- **Never force-push** `main` or any branch with an open PR.
- Run the relevant quality gates before requesting review.

## Vendored OpenTaxSolver is not ours to edit

We **vendor** OpenTaxSolver, we do not fork it. Never change what OTS computes —
not the release tarballs, not the generated amalgamations, and not
through a patch function in `ots/amalgamate.py`. This holds even when the defect
is proven and the fix is one character.

When you find a defect in OTS's tax logic:

1. Report it upstream. Stage the report in `docs/upstream-ots-reports.md`.
2. Record it locally as a **strict-xfail** test plus a known-defect signature in
   `tests/taxcalc/taxcalc_policy.py`. The xfail is the durable record and flips on
   its own once a release carries the correction.

Patching the vendored source instead would fork it invisibly: our tree would
silently diverge from the upstream we claim to wrap, with nothing in the OTS
release to show for it.

**The narrow exception is portability and memory safety**, without changing any
computed figure:

- **Portability** covers exactly two things: (i) making the source compile, and
  (ii) the narrow executable-to-library control-flow adaptation, where an entry
  point returns an error instead of terminating the host process. Nothing else
  counts. State resets are explicitly **not** portability.
- **Memory safety** means not reading or writing out of bounds or uninitialised
  memory.

**Any vendored patch needs a registry entry, a witness and an upstream report.**
- The registry entry goes in `ots/ots_patches.py` and names the class
  (`portability` or `memory-safety`, nothing else), scope, exact match counts,
  effect on figures, status and witnesses.
- The witness is a source witness in `tests/ots_patch_registry_test.py` that
  finds the defect in the unpatched tarball source, plus a behavioral witness
  where feasible.
- The upstream report is drafted in `docs/upstream-ots-reports.md`, or the
  entry says why a portability change needs none.
- A test rejects an unregistered patch function, and regeneration stops if a
  patch matches other than its entry says.

When a release fixes the defect, the witness fails and says to retire the
entry. [docs/ots-patches.md](docs/ots-patches.md) has the registry and the
lifecycle.

Before deciding a finding is upstream's, check whether it is actually **ours**:
the mapping layer (`models.py` input maps, `core.py` activation and
orchestration) is our code and gets fixed here.

Two traps worth knowing:

- The generator emits two amalgamations, split by tax year at `SPLIT_YEAR` in
  `ots/amalgamate.py`: `otslib/ots_amalgamation.cpp` (2018-2023, module
  `tenforty.otslib`) and `otslib_from2024/ots_amalgamation_from2024.cpp`
  (2024 on, module `tenforty.otslib_from2024`). They are the only `.cpp` files
  it emits and the only ones compiled; each `.pxd` points at its own
  directory's amalgamation. The 114 per-year `ots_YYYY_*.cpp` files in `otslib/`
  are stale and carry unpatched sources; don't read them as live.
- Editing a generated file without a matching patch function means the next
  regeneration silently reverts you. Change `ots/amalgamate.py`, then regenerate.

## Releasing

Only a release needs the full CI matrix to pass: pull requests and pushes to
`main` skip macOS. Before tagging, run `make release-check` (the full matrix
on `main`, macOS included); fix any failing configuration on a branch checked
with `make release-check REF=<branch>`, merge it, and repeat. Tag only the
commit the check passed; tagging is Mike's step, and publishing waits for
his approval on the `pypi` environment. Never move or delete a pushed tag: if
the release run fails after tagging, fix it through the check loop and release
the next version. No release-candidate tags. The runbook is in
[docs/develop.md](docs/develop.md#runbook).

## Overview

Python library for US federal and state tax computation. Two backends:

- **OTS backend**: Cython bindings to Open Tax Solver C++ code
- **Graph backend**: Haskell DSL → JSON graph specs → Rust runtime → Python API (via PyO3)

## Tech Stack

- **Language**: Python 3.10+ with Cython extensions, Rust (graph runtime), Haskell (tax spec DSL)
- **Build**: setuptools + Cython (OTS), cargo (Rust), cabal (Haskell)
- **Testing**: pytest + hypothesis (Python), proptest (Rust), QuickCheck (Haskell)
- **Quality**: ruff (linting), pre-commit hooks

## Dependency & toolchain versions

All three toolchains track newest-compatible versions on the latest stable
compiler. All three commit a lockfile so `main` builds reproducibly, but the
Python lockfile pins less than the other two: the Python package is a published
library, while the Rust crate and the Haskell spec are not published on their
own. The Rust crate does ship compiled inside the Python wheel, which is a
concrete reason to track `Cargo.lock`: it pins what goes into the shipped
extension.

- **Python (uv)**: loose `pyproject.toml` constraints, plus a committed `uv.lock`
  that pins development and CI. The ranges are what PyPI consumers resolve
  against, so they are a claim about what tenforty supports; `uv.lock` never
  ships in the sdist or wheel and cannot pin consumers. CI runs with
  `UV_LOCKED=1`, so every job uses the lock as committed and fails if it is
  stale, except the newest-dependencies job, which resolves fresh against
  `pyproject.toml` to keep testing the claim. Bump with `uv lock --upgrade`
  (Dependabot groups these), and relock in the same PR as any `pyproject.toml`
  change.
- **Rust (cargo)**: semver `Cargo.toml` → exact `Cargo.lock`; bump with `cargo update`.
- **Haskell (cabal)**: lower-bounds-only `.cabal` (no PVP upper bounds —
  `tenforty-spec` is unpublished) → exact `tenforty-spec/cabal.project.freeze` at a
  pinned `index-state`, compiler pinned via `with-compiler`; bump with
  `cabal update` → bump `index-state` → `cabal freeze`. GHC: the latest stable the
  pinned deps **and the dev toolchain** build against — hlint/ormolu track GHC via
  `ghc-lib-parser` and lag it, so the linter sets the practical ceiling (currently
  9.12.x). This keeps one compiler for the project and all dev tools.

Rust and Haskell lockfiles are tracked, and `main` builds against them. If a newest
combination breaks the build or tests, pin that one package back in the lock or
freeze rather than rolling the whole tree back. For Python, a break in the
newest-dependencies job means the supported range is wrong: fix the code, or
tighten the `pyproject.toml` bound.

## Development Commands

- `pip install -e ".[dev]"` — Install in dev mode
- `pytest` — Run tests (uses dev profile by default)
- `pytest --hypothesis-profile=ci` — Run with CI profile (500 examples)
- `make test-deep` — Deep property sweep (10,000 examples, all cores)
- `make test-soak` — Soak (100,000 examples, all cores)
- `uv run make -C ots clean generated install` — Regenerate OTS bindings (both
  outputs), then run the pre-commit hooks
- `make graph-build` — Build graph library (interpreter only)
- `make spec-graphs` — Generate JSON graphs from Haskell specs
- `make forms-sync` — Sync generated JSON graphs into `src/tenforty/forms/`
- `cd crates/tenforty-graph && cargo test` — Run Rust graph backend tests

## Quality Gates

Prefer `make` targets over running underlying commands directly. The full graph-backend
QA sequence (Claude Code exposes it as the `/graph-qa` slash command):

1. `make spec-fmt` — Format Haskell code
2. `make spec-lint-strict` — Lint Haskell code
3. `make spec-graphs` — Generate JSON graphs
4. `make forms-sync` — Sync graphs to Python
5. `make env-full` — Rebuild optimized Rust extension
6. `make run-hooks` — Run pre-commit hooks
7. `uv run pytest tests/ -q --tb=line` — Run the test suite

If the graph backend tests in `tests/backends_test.py` fail to load the compiled
module (or `evaluate` raises on a fresh graph), the `.so` is out of sync — run
`make env-full`.
Never bypass pre-commit hooks with `--no-verify`; fix the underlying issue instead.

### Sweeps expected for substantive engine changes

The per-PR suite runs the `ci` hypothesis profile (500 examples) — enough to
gate a change, not to hunt rare corners. For a **substantive change to a compute
engine** (the Rust graph runtime, the OTS mapping/orchestration, or the Haskell
spec/graph — not docs, tests, or tooling), run all three deeper sweeps and note
the result in the PR:

- **Deep hypothesis sweep** — `make test-deep` (10,000 examples). Catches obscure-threshold conjunctions the 500-example gate clears only
  intermittently. Targeted boundary-straddling strategies (tenforty-g79) are the
  higher-leverage complement; reps are the safety net under them. The target
  fans the sweep across all cores; `uv run pytest --hypothesis-profile=deep` is
  the same sweep serial, and is what to reach for when a failure
  needs reproducing without worker output interleaved.
- **OTS regression + cross-backend parity** — the `tests/parity/` suite, so the
  OTS and graph backends still agree.
- **taxcalc differential** — `TENFORTY_TAXCALC=1 uv run pytest tests/taxcalc/`
  (install with `uv sync --group taxcalc`), the value oracle against
  Tax-Calculator.

These are complementary nets: the differential pins **numbers**, parity pins
**backend agreement**, and the property sweep pins **shape/structure** the other
two are blind to. None runs in the per-PR gate; they are the author's
responsibility on an engine change.

Above those sits an ad-hoc fourth, expected of nothing: **`make test-soak`** (100,000
examples). Reach for it when a change is
large enough that `deep` is not reassurance, because `deep` is a coin flip on the
rarest defects rather than a net — the float-boundary drop in `derived_chain_factor`
sat at a per-example hit rate near 2e-5, which `deep` clears about one run in five,
and it was found by luck. But reps are the instrument of last resort. Once a corner is
**characterized**, write a strategy that lands on it (`_BINADE_EDGE` in
`tests/graph_autodiff_properties_test.py`) rather than buying it with reps: the defect
that cost `deep` a full sweep to hit falls out of the 500-example `ci` gate in fifteen
seconds once the strategy aims there.

Both targets report the 20 slowest test phases and Hypothesis statistics.
Check successful and invalid examples per property when comparing runs.
A single slow property can keep one worker busy after the others finish.
Editable installs and wheels build the Rust extension in release mode with
integer overflow checks enabled.

For the deep sweep to reach a property, that property must **inherit** the
profile's example count:

- **Invariant / corner-hunting property tests** (monotonicity, continuity,
  wiring, gradients — cheap, one or two evaluations per example) omit
  `max_examples`, so they run 500 under `ci`, 10,000 under `deep`, and 100,000
  under `soak`.
- **Oracle / expensive tests** (parity across both backends, the taxcalc
  differential, the Newton solver) pin an explicit, bounded `max_examples` with a
  one-line reason — 10k of a slow example is prohibitive and adds nothing to a
  value/agreement oracle, so these deliberately do **not** scale.
- **The Hypothesis correctness profiles disable per-example deadlines.** Every
  profile registered in `tests/conftest.py` (`ci`, `dev`, `deep`, `soak`) sets
  `deadline=None`, stated once there, so a property or oracle test needs no
  `deadline=` of its own; existing `deadline=None` decorators are redundant but
  harmless. A Hypothesis deadline is measured after an example returns: it
  flags a slow example, it never interrupts a hung one. On a shared, loaded
  machine it failed parity and solver oracles on timing alone, which is not a
  tax assertion (tenforty-up2k). Hang protection is a job-level timeout, not
  this.

## Python Style

- Use modern type hints (PEP 604 unions with `|`, generics without `typing` module)
- Prefer `pathlib.Path` over `os.path`
- No summarizing comments — code should be self-documenting
- Use descriptive variable names over comments
- Keep functions focused and small
- Prefer explicit imports over star imports

## Architecture

- `src/tenforty/` — Main package
  - `core.py` — evaluate_return(), evaluate_returns() API
  - `backends/graph.py` — Graph backend (Rust runtime via PyO3)
  - `otslib/`, `otslib_from2024/` — Cython bindings to OTS C++ code, one
    extension module per group of tax years
  - `_ots_extension.py` — finds the OTS modules and dispatches each call by year
- `tenforty-spec/` — Haskell DSL defining tax form computations as graphs
- `crates/tenforty-graph/` — Rust graph runtime (eval, autodiff, solver, WASM, Python bindings)
- `ots/` — OTS build tooling (see `ots/README.md` for amalgamation rationale)
  - `amalgamate.py` — Generates each output's amalgamation and bindings from OTS tarballs
  - `ots.template.pyx` — Cython template
- `tests/` — pytest + hypothesis tests
  - `tests/parity/` — Cross-backend (OTS vs graph) parity tests

## Key Patterns

- Property-based testing with hypothesis for tax calculations
- Monotonicity invariants (more income → more tax)
- Per-year OTS file splitting for organization
- Self-referential structs via `ouroboros` for Rust FFI lifetime management

## Independent expected values

Never run tenforty (either backend), its generated graphs, or its tax-table
implementation to generate or adjust expected tax values. Passing tests are not
evidence that their expectations are correct. Do not tune expectations or
tolerances to observed output.

Label each value example with its evidence kind, source URL and page/table/line:

- **Published worked example**: copy the inputs and answer from the official
  workbook; identify the example. This is the strongest value evidence.
- **Published table row**: transcribe the row and column from an official table;
  identify the exact interval, status and year. A derived whole return that uses
  that row is still an independent derivation, not a published worked example.
- **Independent derivation**: derive from official instructions without access
  to our implementation or its output. Preserve the arithmetic, assumptions,
  rounding, source retrieval date, and the independent derivation's identity.
- **Unverified legacy**: retain existing tests whose independence is not yet
  established, but do not present them as tax-law evidence. Existing backend
  snapshots are regression checks only; do not create new expected-tax snapshots.

It is fine to run tenforty to check independently established expectations.
Parity, finite-difference and metamorphic tests also remain useful structural
checks, but cannot establish independent tax values. Record precision tolerances
from the published rounding/table rules, not from the observed mismatch.

See `docs/validation/state-fixtures/README.md` for the state fixture evidence.

## Code Review Focus

- Tax calculation correctness
- Hypothesis strategy robustness (no NaN/infinity)
- OTS binding safety (memory management, argv handling)
- Graph backend FFI safety (ouroboros patterns in python.rs, wasm.rs)
