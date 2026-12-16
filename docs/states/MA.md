# Massachusetts (Form 1, 2024 and 2025)

Graph computes Massachusetts Form 1 for full-year residents in 2024 and 2025,
and `backend="auto"` sends these returns to graph. OTS computes earlier years.

## What each result means

| Result field | Form 1 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Massachusetts AGI: line 7 of the line 27 No Tax Status worksheet (line 10 plus Schedule B line 35 and Schedule D line 19) | not a tax |
| `state_taxable_income` | Line 19, 5.0% income after exemptions | not a tax |
| `state_total_tax` | Line 28 less line 29, the Limited Income Credit | After the Limited Income Credit. Before line 30 (tax paid to other states) and line 31 (other credits), which are not inputs |

A return that qualifies for No Tax Status (line 27) owes 0. Line 22 uses the
printed 5.0% tax table when line 21 is $24,000 or less. Every line is in whole
dollars, rounded half up, as the form requires.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.MA(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Schedule B taxes interest on other states' bonds, but not on U.S. or Massachusetts bonds (line 6a). The federal amount does not say which bonds paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |

## Assumptions reported

- `ma.form_1.line_11.one_earner`: on a joint return, line 11 (Social
  Security, Medicare and self-employment tax, capped at $2,000 per person)
  treats all wages as one spouse's. This is reported in `result.assumptions`.
  For two earners the household could deduct up to $2,000 more. Both backends
  use this convention. A per-spouse input is tracked as tenforty-r6ap.

## Inputs refused or not read

- `filing_status="Widow(er)"` is refused. Massachusetts has no qualifying
  surviving spouse status (OTS refuses it too).
- `dependent_exemptions` and `state_adjustment` are refused when nonzero.
  Line 2b counts $1,000 per dependent from `num_dependents`.
- Itemized deductions do not change Massachusetts tax. The exception is line
  2e, medical and dental expenses, which is federal Schedule A line 4 when the
  federal return itemizes. The public itemized amounts (`federal_itemized`,
  `itemized_deductions`) enter Schedule A as "other" deductions, so medical
  expenses inside them are missed. Known gap: tenforty-xune.
- `incentive_stock_option_gains` affects only the federal AMT.
- Income the inputs cannot place exactly turns No Tax Status and the Limited
  Income Credit off rather than granting them. This covers Schedule D lines
  other than 1a and 8a, pensions, Form 4797 and federal adjustments. Turning
  them off means more tax, never less.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Tax table | 5% of (line 21 + $25) | The printed row | The table prices each $50 row at its midpoint (upstream report 23 (d)) |
| `state_total_tax` | Line 28 | Line 28 less line 29 | Decision 3 below; the OTS map does not fill line 29 (tenforty-we49) |
| Capital gains, age 65 | Refused | Computed | OTS has no Schedule D and omits gains from No Tax Status (tenforty-r91.14) |
| No Tax Status | Tests wages only | Full line 27 worksheet | The worksheet includes Schedule B and D income |
| `tax_exempt_interest` | Ignored | Read with the required fact | Schedule B line 1 includes it |
| 4% surtax base | Line 19 | Lines 21 + 23a + 23b + 24 | Schedule 4% Surtax lines 1-4 |

## Decisions

1. **Age 65 exemption is $700 per person** (2026-12-16). The 2024 and 2025
   Form 1 line 2c prints "× $ 700". A text extraction reads it as $1,700, but
   the page image shows $700. The instructions and M.G.L. c.62 §3.B(b) ("seven
   hundred dollars") agree. The spouse box counts on joint returns only.
2. **Tax-exempt interest needs the other-state part** (2026-12-16). OTS
   accepts the input, so graph reads it rather than refusing it, and requires
   the part Massachusetts taxes (Schedule B lines 1 and 6a). Pennsylvania uses
   the same fact name.
3. **`state_total_tax` is after the Limited Income Credit** (Mike, 2026-12-16).
   It reports what the family owes. Without the credit, a single filer at
   $8,001 would owe $149 against $0 at $8,000. The credit follows the Form 1
   line 29 worksheet (2024 instructions printed pp.13-14, 2025 pp.14-15): Single up to
   $14,000; head of household up to $25,200 and joint up to $28,700, each plus
   $1,750 per dependent; married filing separately is not eligible.
4. **Medical expenses inside an itemized aggregate** are a documented gap
   (2026-12-16, tenforty-xune).
5. **Joint line 11 uses the one-earner convention** and reports it (accepted
   2026-12-16; see above).
6. **Widow(er) is refused** (2026-12-16). Massachusetts has no such status,
   and OTS refuses it too.

Evidence: [tax table and worksheet derivations](../validation/derivations/ma-2024-2025-worksheets.md),
[No Tax Status rules](../validation/state-fixtures/MA-2024-2025-NTS.md).
