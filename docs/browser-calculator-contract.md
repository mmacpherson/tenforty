# Browser calculator contract

The browser calculator consumes a versioned contract rather than naming tax-form
graph nodes in UI code. The machine-readable source is
[`browser_contract.json`](../crates/tenforty-graph/demo/browser_contract.json).
It is generated from the same Python graph mappings used by `GraphBackend`, then
checked against the resolved graphs and independent pinned scenarios.

## Supported surface

Contract version 1 covers tax years 2024 and 2025, federal-only calculations,
all 50 states, and the District of Columbia. “Covered” means the resolved graph
contains the declared nodes and can calculate the listed public concepts. It does
not imply that every line of every return is modeled.

The graph is validated for federal-only returns, for AZ, CA, IL, IN, MA, ME,
MI, MS, NC, NJ, NY, OH, OR, PA and VA (both 2024 and 2025), and for the eight
states without an income tax (AK, FL, NV, SD, TN, TX, WA, WY);
each jurisdiction's `validated` flag and `exclusion_reasons`, per year, come from
`tenforty.graph_scope`. Two rules use them:

- `BrowserTaxRuntime` applies scope per year, like Python: it computes a
  validated jurisdiction-year and refuses any other unless constructed with
  `allowUnvalidated: true` (a real boolean), the same acknowledgment as
  Python's `allow_unvalidated=True` (tenforty-s48h).
- The calculator menu offers a jurisdiction only when every supported year is
  validated, so a return keeps its state as the year changes. A shared link to
  any other jurisdiction, including one validated only in the link's year, is
  refused with a notice naming the years it is validated for.

- `BrowserTaxRuntime` surfaces both federal and state `reported_assumptions`
  in `evaluate().assumptions` (including `federal.form_8959.line_1.w2_box_1_used_as_box_5`
  on every positive-wage 2024–2025 return, federal-only and state alike, because
  W-2 box 5 Medicare wages are taken equal to box 1 for Form 8959; pre-tax
  elective deferrals such as traditional 401(k) contributions reduce box 1
  without reducing box 5, which can understate Additional Medicare Tax near or
  above the $200,000 / $250,000 / $125,000 thresholds). Keep `w2_income` at box 1.

State and combined next-dollar slopes are shown on state returns
(`state_slopes.available` is true), and follow Python's state planning switch.
If raising an input from zero directly requires a state fact the browser
cannot collect, that input keeps its federal rate and returns `null` for
state and combined rates. For example, California needs the taxable portion
of other Schedule 1 income. Other inputs, such as wages, keep their rates.

Until tenforty-s48h.76 they were withheld, because whole-dollar rounding read a
zero state slope for IL, MS and OR. If the contract ever withholds them again,
`BrowserTaxRuntime` returns `null` for the state and total parts and no option
restores them; the federal slopes and the tax curve remain.

The public inputs cover wages, interest, dividends, capital gains and losses,
self-employment income, rental income, other Schedule 1 income, aggregate
itemized deductions, ISO exercise spread, and the business fields needed for the
qualified-business-income limitation. Filing status and jurisdiction are explicit
dimensions. Missing inputs default to zero; qualified dividends are included in
ordinary dividends; and the Social Security wage-base interaction is derived for
non-joint self-employed filers exactly as it is in `TaxReturnInput`.

For Washington returns with positive long-term capital gains, the calculator
shows the same disclosure as Python. The separate Washington capital gains
excise tax is outside the state and combined totals.
[Washington Department of Revenue](https://dor.wa.gov/taxes-rates/other-taxes/capital-gains-tax)

The direct outputs are federal AGI, taxable income, QBI deduction, AMT,
self-employment tax, NIIT, Additional Medicare Tax, federal total tax, and each
state graph's available AGI, taxable-income, and total-tax quantities. Derived
outputs have named formulas:

- federal income tax is federal total tax less self-employment tax, NIIT, and
  Additional Medicare Tax;
- combined total tax is federal total tax plus state total tax;
- federal, state, and combined effective rates divide their respective tax by
  federal AGI and return zero when AGI is non-positive.

A next-dollar rate means the composed right-hand derivative of a public output
with respect to every graph node written by one public input. That includes
federal fan-out, state-side nodes, and active derived inputs. A single accidental
node-to-node partial is not a public marginal rate. The WASM boundary returns a
grouped gradient vector: smooth public inputs share one reverse traversal per
output, while active thresholds retain the graph runtime's right-hand convention.
The calculator derives combined effects by adding the federal and selected-state
vectors entry by entry, while state slopes are available (see above).

A state's assumptions that the graph reports by a line (its manifest
`line_conventions`) are in the contract as `reported_assumptions`, per year:
each has the Python assumption id, its condition node and its text.
`BrowserTaxRuntime.evaluate()` returns `assumptions`, the ones whose condition
is 1 for the return, and the page lists them beside the state figures. The
browser supplies no state facts and never determines the earned income
credit, so each applies as written. Assumptions Python adds in its own code,
rather than by a graph line, are not in the contract.

## Failure and accuracy contract

Unknown years, jurisdictions, filing statuses, public inputs, missing graph nodes,
non-finite values, and unsupported state/year input combinations are errors. They
must never be converted to a displayed zero. A state quantity that the state graph
does not define is `null`; a modeled no-income-tax result is numeric zero.

The executable contract has two halves:

1. Python tests regenerate the manifest and compare its pinned federal and state
   values and gradient regions with `GraphBackend`.
2. The Pages smoke test loads the same manifest through the public WASM API,
   validates every declared node for both years and every jurisdiction, and runs
   the same pinned values and gradient vectors. The gradient pins cover an
   ordinary bracket, capital-gain stacking, AMT, Additional Medicare Tax and
   NIIT, and a state-side income node. A deliberately stale node must raise.
   A pinned case may also list `expected_assumptions`, which the page must
   report and Python's `evaluate_return` must include.

This makes the checked-in scenario values a bridge between Python and the browser
rather than deriving either side's expected result from the other at test time.

## Provenance and limitations

The per-year metadata in the contract comes from the resolved graph generated by
the Haskell tax specification and includes the graph's SHA-256 fingerprint.
OpenTaxSolver and Tax-Calculator remain independent test references; neither is a
browser computation backend.

The contract records its user-visible limitations directly. The initial browser
surface excludes dependent-related federal credits and ambiguous aggregate state
adjustment/exemption inputs. The deduction choice is explicit: `Auto` (the
default) takes the larger deduction, `Standard` forces the standard deduction,
and `Itemized` forces the supplied amount even below the standard deduction.
Results estimate modeled income taxes before payments and
refundable credits and are not tax-return filing advice.

Regenerate and validate after changing a Python mapping or public concept:

```console
uv run python scripts/generate_browser_contract.py --write
uv run pytest tests/browser_contract_test.py
node scripts/smoke_wasm_demo.mjs target/pages
```

The calculator renders its supported fields and dimensions from this contract.
Its DOM layer passes a public scenario to the same calculation boundary exercised
by the Pages smoke test; that test also round-trips every pinned scenario through
the share-link encoding before comparing its WASM result with Python. Share links
put scenario data after the URL fragment marker so it remains client-side.
