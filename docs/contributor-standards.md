# Contributor standards

Use this guide when writing or reviewing a change to tenforty, whether
you're a human or a coding agent. Start with two questions. Can someone
using the package tell what we assumed? Can a reviewer reproduce the
answer from the tax authority's instructions?

**Must** applies whenever the change touches that behavior. **Should**
describes the usual approach. Explain a different choice in the pull
request. **Nice to have** is optional.

## Write for someone doing one return

Picture a newcomer with little time and no project context. They read
the README from the top, look up the federal inputs, then go straight to
their state. They may never read the backend guide.

**Must**

- Add at most one new line and a link to the README per PR. Updates to
  existing examples are fine. Put the details in the relevant guide.
- Put a limitation where it changes a decision. Say who can use the
  estimate, which years it covers, what the result includes and which
  taxes the reader must handle separately. Name the public field.
- Make examples runnable with the stated installation. Give the imports,
  tax year and filing status. Explain any fact the reader has to look up.
  Check the example through the public API. Apply the same evidence rules
  to a dollar figure in prose as to one in a test.
- Use the reader's vocabulary first. Explain a form line or acronym when
  it matters. Keep internal issue IDs and implementation history out of
  instructions to users.

**Should** Open a state page with scope, a short call and how to read
the result. Then explain the first likely surprise, such as a spouse's
income affecting a credit.
Put line mappings, unusual cases and sources farther down. Link directly
to the relevant section. Run the page's code blocks in a test, as
[the README tests](../tests/readme_examples_test.py) do.

**Nice to have** Ask a fresh reader to try the example with their own
filing status and explain what the total means.

## Design an API people can explore

Imagine a caller who has just installed tenforty. They have a Python
prompt, a filing status and a few income figures. Can they make a first
call and explain the result without opening the source?

**Must**

- Give each public number a precise meaning. State the units. For a rate,
  name the numerator and denominator, distinguish a percentage from a
  fraction and define what happens when the denominator is zero or
  negative. For a total, say which taxes and credits it includes, what it
  leaves out and whether payments and withholding have been applied.
- Keep a field's meaning stable across single returns, batches, backends
  and the browser. Before reusing a name, check the
  [known result field differences](migrating-to-graph-default.md#result-fields).
  For example, dividing tax by adjusted gross income and dividing it by
  taxable income answer different questions. Give a new measure a distinct
  name. Document any change to an existing meaning and provide a migration
  path.
- Distinguish a computed zero from an unavailable or inapplicable result.

**Should**

- Keep an ordinary return short to write. Preserve the keyword call when
  adding structured inputs for complex cases. Make accepted values such
  as filing statuses discoverable through public types or the function's
  docstring. Link to machine-readable coverage when support varies by
  year, state or feature. See `tenforty.graph_scope` for graph coverage
  and [`tenforty.state_facts.available(state, year)`](state-facts.md)
  for state-specific inputs.
- Make explanations checkable. Can the caller identify the income counted,
  deductions taken, credits applied, taxes included and assumptions made?
  Prefer named, typed fields for amounts people need to compare. When a
  breakdown is unavailable, say what the result can establish.
- Report decisions alongside amounts where possible. For example, show
  both the deduction choice and the amount when designing a new result
  for standard or itemized deductions. Subtracting taxable income from
  adjusted gross income can fold several deductions together.
- Review a change from the public entry point. Start with
  `inspect.signature(tenforty.evaluate_return)` and
  `help(tenforty.evaluate_return)`.
  Try one return, inspect the result, then change one input and compare.
  Check that the reported fields support the explanation. This checks
  usability. Establish the expected tax independently as described below.

**Nice to have** Ask someone unfamiliar with the package, or an agent
with no repository context, to try the same task. Record where they had
to guess, read implementation code or reconstruct a missing figure.

## No surprises for callers

**Must** Trace what happens when an input is omitted, explicitly zero or
false, and supplied with a value that changes the answer. Preserve the
distinction wherever it matters. If a necessary fact is missing and there
is no justified default, raise a typed error that explains how to supply
it. When we make a material choice for the caller, report it with the
result. Say what we chose, why it matters and how to change it. A note
buried in a state page cannot do that job alone.

For example, household wages alone cannot tell us whether both spouses
have qualifying income for [Ohio's joint filing credit](states/OH.md).
On a joint graph return, check that omitting
`spouses_both_have_qualifying_income` raises a required-fact error.
Check that an explicit `False` lets the calculation proceed without the
credit. With `True`, use a case where the credit changes the result.

**Should** Test a single return and a mixed batch. Check which row gets
the assumption or error. Where applicable, check the browser, planning
calls and the default backend as well. For a solver, verify the returned
input with a fresh public evaluation. For a required fact, try the remedy
printed in the error. See [state facts](state-facts.md) and
[error handling](error-handling.md).

## Establish the number before running the code

**Must** Use the IRS or the relevant state authority for the specific
year. Record the URL, retrieval date, form revision, page and line or
table, filing status, inputs, elections and rounding. Label the evidence.

| Evidence | What to preserve |
| --- | --- |
| Published worked example | Example identifier, original facts and published answer |
| Published table row | Exact interval, endpoint rules, column and printed amount |
| Independent derivation | Who derived it, assumptions, intermediate lines and arithmetic, including any table lookup |
| Unverified legacy | Existing regression coverage whose independent basis is unknown |

A whole return calculated using a published row is an independent
derivation. Work it out without seeing tenforty's implementation or
outputs. If you've already seen the answer, give a fresh reviewer the
facts and official sources alone. Save the derivation and link the test
to it. Check the transcription in both directions, including the year,
column and units. See [federal validation](irs-validation.md) and the
[state fixture archive](validation/state-fixtures/README.md).

Never generate expected taxes or tune tolerances from either tenforty
backend, a generated graph or our table code. Derive any allowance from
the published rule. Run the implementation after establishing the answer.

**Should** Pair an ordinary case with a case on each side of a threshold.
Test equality at the boundary and use cents when allowed. Keep a test
that would fail if the intended correction were undone.

**Nice to have** Independently transcribe the same example twice when a
table is hard to read.

## Investigate disagreements

**Must** Use comparisons with Tax-Calculator, NBER TAXSIM and OpenTaxSolver
(OTS) to test a specific claim. For example, compare the same tax line
before credits on both sides. OTS shares code with our OTS backend.
Two programs can also share a mistake. The form and instructions decide
the expected value.

1. Reduce the difference to a reproducible synthetic return. Record the
   calculator and version or run date, request, results and signed delta.
   Match year, filing unit, income definitions, deductions, rounding,
   credits and the exact quantity compared. Keep personal data out of
   external services.
2. Find the first differing line. Check our input mapping, activation,
   elections and output mapping before assigning fault. Separate a
   difference in scope from a defect. Preserve unresolved discrepancies
   with the evidence needed to settle them.
3. **If the defect is ours**, fix it in the PR and keep a regression
   test. If an unrelated defect is outside the scope of the change,
   track it separately, explain it in the PR and keep a strict expected
   failure linked to the finding.
4. **If the defect is upstream**, draft a report with the reproducer.
   In an automated comparison, add a strict expected failure and a
   known-defect entry in the comparison policy. Limit the entry to the
   affected inputs and fields. Derive the sign and size of the difference
   from its cause. Run the reproducer with that entry disabled so the
   test detects an upstream fix. Keep checking all other differences.

Use `pytest.mark.xfail(strict=True)` with a specific reason and a link to
the finding. Isolate the failing assertion so unrelated errors still fail.
Never skip the case or widen a tolerance to make it pass. Investigate
any unexpected pass. Once the fix is verified, retire the expected failure
and any matching policy entry together. Keep the regression test.

| Comparison | Where to record the evidence |
| --- | --- |
| Tax-Calculator | [Differential audit](taxcalc-differential-audit.md), [policy](../tests/taxcalc/taxcalc_policy.py), [witnesses](../tests/known_defects_test.py) and [draft reports](upstream-taxcalc-reports.md) |
| Graph and OTS state returns | [Parity policy](../tests/parity/state_parity_policy.py), [witnesses](../tests/parity/backend_parity_test.py) and [draft OTS reports](upstream-ots-reports.md) |
| Manual TAXSIM check | Record the input mapping, output field, run date and discrepancy alongside the relevant derivation or audit. Link the reproducer. |

Contributors and agents prepare drafts only. The maintainer reviews and
files upstream reports. Never change vendored OTS tax logic.
For OTS defects, follow the [repository rules](../AGENTS.md) and record
the known-defect signature in
[`tests/taxcalc/taxcalc_policy.py`](../tests/taxcalc/taxcalc_policy.py).
It specifies which cases are affected and how much each field can differ.
See the [patch registry](ots-patches.md) for portability and memory safety.

## Review the change

**Should** Start with a failing example for a bug. Check the fix through
the public entry point and keep a nearby case that should stay unchanged.
For a user-visible change, update the affected guide and migration advice
in the same PR. Keep specialist detail in the source or validation notes.

In the PR, explain the user impact, cite the evidence, identify
what remains uncertain and list the checks run. Choose the
[quality gates](../AGENTS.md#quality-gates) for the code you changed.
After changing a form, run `make spec-graphs` and then `make forms-sync`.
After Rust or form changes, rebuild with `make env-full` before testing.
Use `uv run --no-sync pytest` to keep installed optional dependency groups
intact. See [development setup](develop.md) for the tools.
