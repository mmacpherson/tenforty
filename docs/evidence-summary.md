# Evidence Summary

This page lists, for each kind of return and the engine that computes it, what
the tests check against independent published values and what they only check
structurally. The default, `backend="auto"`, computes 2024–2025 federal returns and states in
graph scope on graph, computes OTS-covered returns (such as 2018–2023 federal
and OTS-supported state returns) on OTS, and refuses unsupported state-year
combinations with `UnsupportedReturnError`. `backend="graph"` refuses a state
outside graph scope unless `allow_unvalidated=True`, and `backend="ots"`
computes returns covered by OTS and refuses the rest. The suite's headline test count does not certify a typical
return. Many tests repeat one regime at many points, and many check agreement
or shape rather than dollar values.

## The four kinds of check

- **Independent value evidence.** Expected amounts come from official
  publications: a published worked example, a transcribed table row, or a
  derivation from the official instructions made without access to tenforty or
  its output, with its arithmetic archived. Only this kind establishes that a
  dollar amount is right. The rules are in
  [Independent state fixture evidence](validation/state-fixtures/README.md) and
  the repository's contributor guide.
- **Parity.** OTS and graph agree (`tests/parity/`,
  `tests/graph_default_compat_test.py`). This catches a regression in either
  engine, but two engines can share a defect.
- **Snapshot.** Legacy expected values whose independence is not established.
  They detect change; they are not tax-law evidence.
- **Property.** Invariants such as monotonicity, finite-difference agreement and
  identities between outputs, swept by hypothesis. These find real defects but
  do not establish dollar values.

[Tax-Calculator](taxcalc-differential-audit.md) is a separate, independently
written federal model. Agreement with it is strong evidence but not authority:
disagreements are adjudicated against the IRS forms, and it has been wrong in
both directions.

## Federal, 2024–2025 (graph)

The value evidence below is established on the graph engine, which computes
these returns by default. On `backend="ots"`, federal 2024–2025 returns are
checked against graph by parity
(`tests/parity/`), and some value suites also run on OTS (for example
`tests/deduction_choice_values_test.py` and `tests/obbba_2025_test.py`).

| Regime | Independent value evidence | Beyond it, structural only |
|---|---|---|
| Wages, interest, dividends, capital gains; Form 1040 line 16 | Every published IRS Tax Table row, and hand-worked Tax Computation and Qualified Dividends and Capital Gain worksheets (`tests/federal_tax_table_test.py`, [federal brackets](validation/derivations/federal-brackets-2024-2025.md)); Tax-Calculator differential | Property sweeps over combinations |
| Deduction election (`standard_or_itemized`) | Blind derivation of whole returns under each election ([deduction choice](validation/derivations/deduction-choice-2024-2025.md), `tests/deduction_choice_values_test.py`) | |
| Additional standard deduction for blindness (`filer_blind`, `spouse_blind`) | Independent derivation of 180 wages-only returns, 2018–2025, from the IRS age/blind chart and Tax Table rows ([evidence](../tests/fixtures/blind-filers/evidence.md), `tests/blind_filer_fixture_test.py`; graph 2024–2025, OTS 2018–2025) | Maine 2024–2025 counts the blind boxes in its line 17 standard deduction, pinned by an independent derivation of 308 Form 1040ME returns ([evidence](../tests/fixtures/me-standard-deduction/evidence.md), `tests/me_standard_deduction_fixture_test.py`); other states' blindness provisions are not applied, and the records are checked structurally (`tests/blind_inputs_test.py`) |
| Standard Deduction Worksheet for Dependents (`filer_claimable_as_dependent`, `spouse_claimable_as_dependent`) | Independent derivation of 464 returns, 2018–2025 (244 claimable, 220 controls), from each year's worksheet, Schedule SE, Form 8995 and Tax Table rows ([evidence](../tests/fixtures/claimable-dependent/evidence.md), `tests/claimable_dependent_fixture_test.py`; graph 2024–2025; OTS 2018–2025 where the worksheet gives the basic amount, a refusal elsewhere) | Form 8615 and state dependent-filer rules are not applied; the records and refusals are checked structurally (`tests/claimable_dependent_inputs_test.py`) |
| Social Security, IRA, pension and unemployment income (`social_security_benefits`, `taxable_ira_distributions`, `taxable_pensions`, `unemployment_compensation`) | Independent derivation of 864 returns, 2024–2025, every Social Security Benefits Worksheet line, plus Pub. 915 Examples 1–4 as published ([evidence](../tests/fixtures/retirement-income/evidence.md), `tests/retirement_income_fixture_test.py`; graph, and the OTS reference for the rows it can express) | State retirement provisions are not applied; the records and refusals are checked structurally (`tests/retirement_income_test.py`) |
| Credit for the elderly, age route (Schedule R boxes 1, 3, 7, 8) | Independent derivation of 342 returns, 2024–2025 (340 computed), and the Schedule R and Pub. 524 examples as Schedule R arithmetic ([evidence](../tests/fixtures/schedule-r/evidence.md), `tests/schedule_r_fixture_test.py`) | The under-65 disability route and line 13b are not computed; OTS does not compute Schedule R |
| 2025 OBBBA: SALT phase-down, Schedule 1-A tips, overtime, vehicle interest, senior deduction | Blind source-only inventory with an IRS-only spot check ([OBBBA](validation/derivations/obbba-2025.md), [review](validation/derivations/obbba-2025-review.md), `tests/obbba_2025_test.py`) | The randomized Tax-Calculator strategy does not yet sample Schedule 1-A, age or SALT dimensions |
| Child tax credit and credit for other dependents | Blind derivations ([CTC](validation/derivations/ctc-2024-2025.md), [ODC](validation/derivations/odc-2024-2025.md)) | Refundable ACTC and dependent care are not computed |
| Earned income credit (`federal_earned_income_credit`, a payment outside `federal_total_tax`) | Every row of the published 2024 and 2025 EIC Tables (`tests/eic_table_test.py`); blind whole-return scenarios ([EITC](validation/derivations/eitc-2024-2025.md)) | `eitc_eligible=False` gives a determined 0; `eitc_eligible=True` with `num_eitc_children` computes it; otherwise `None` (not determined), and always `None` on OTS. [Separate filers](#separated-parents) need a qualifying child and a separation test |
| Self-employment tax, NIIT, Additional Medicare Tax, QBI | Tax-Calculator differential, with each disagreement adjudicated against the IRS form ([audit](taxcalc-differential-audit.md)) | Wiring tests in `tests/subordinate_forms_test.py` and `tests/qbi_form_8995a_test.py` |
| AMT, including ISO gains | Tax-Calculator differential; Form 6251 derivations for specific lines ([line 8z](validation/derivations/form-6251-line-8z-2024-2025.md)); blind derivations of the `federal_itemized` AMT amount ([2024–2025](validation/derivations/federal-itemized-amt-2024-2025.md), both backends) | The deprecated `itemized_deductions` scalar keeps each backend's shipped AMT convention as a bounded, reported transition exception (F12, `tenforty-nuc6`); no value evidence covers that convention, and for it graph can be less accurate than OTS. Use `federal_itemized` |

Not modeled at all: separate spouses' federal earnings, refundable credits
other than the EIC, and retirement and benefit income. See the [API reference](api-reference.md).

## States in graph scope, 2024–2025

| State | Independent value evidence | Limits |
|---|---|---|
| OR | All 1,004 published tax-table rows, both columns and statuses; subtraction and exemption-credit boundaries; independent derivations with a fresh review ([OR record](validation/state-fixtures/OR-2024-2025.md)) | The state records stipulate federal liability; they do not prove it. Unmodeled Oregon facts are not covered |
| IL | 28 pinned outcomes from blind-derived returns (14 per year); exemption limits and dependent counts; an age-binding source check ([IL record](validation/state-fixtures/IL-2024-2025.md), `tests/il_exemption_allowance_test.py`) | The source cases are under 65, not blind, and not claimable; claimable/blind variants and state modifications are not covered |
| MS | A blind source archive ([MS record](validation/state-fixtures/MS-2024-2025.md)); fresh independent source derivations of exemptions, line-entry rounding, the two-column joint computation and its least-tax allocation proof ([exemptions and rounding](validation/derivations/ms-2024-2025-exemptions-rounding.md), [review](validation/derivations/ms-pr447-review-independent.md), [release check](validation/derivations/ms-release-independent-source-astra.md); `tests/ms_exemptions_rounding_test.py`, `tests/ms_explicit_facts_test.py`, `tests/ms_income_entries_test.py`) | Conditional on required facts: Married/Joint needs both spouses' actual line-13 AGIs and QSS needs `head_of_family_eligible`; nonzero `schedule_1_income`, `tax_exempt_interest` and federal itemized expenses require their Mississippi facts ([State facts](state-facts.md)). MFJ state/total-tax income derivatives and solves are unsupported; `state_adjustment` and `dependent_exemptions` are refused. Historical validation fixtures cover ordinary state-taxable income |
| ME 2024–2025 | Independent state-exemption, deduction and ordinary mixed wage/gain cases in all filing statuses; see the [state fixture index](validation/state-fixtures/README.md) and [mixed-gain derivation](validation/derivations/md-me-all-status-mixed-gain-2024-2025.md) | Prepared state amounts are required when applicable. Specialized gain regimes are outside this evidence. (Maryland remains outside graph scope; local income tax is not a public input) |
| NJ 2024–2025 | Every published Tax Table row, both columns, parsed by script (`tests/nj_1040_tax_table_test.py`); blind derivations of wage-only returns, income categories, losses, NJ-DOP netting, dependent and senior exemptions, rents and lines 28a–28c retirement exclusions ([NJ/VA record](validation/state-fixtures/NJ-VA-2024-2025.md), [gains and business](validation/derivations/nj-gains-business-2023-2025.md), [exemptions and rents](validation/derivations/nj-exemptions-rental-2024-2025.md), [retirement exclusions](validation/derivations/nj-retirement-exclusion-2024-2025.md); `tests/nj_1040_graph_test.py`, `tests/nj_retirement_exclusion_test.py`) | Federal amounts are taken as the NJ category amounts unless `state_wages` is given (NJ-BUS-1 and NJ-DOP adjustments are not modeled). Line 41 property tax and line 31 medical deductions, `taxable_other_income`, `taxable_exempt_interest`, and the age-62 / `eligible_spouse_income` retirement facts are required when applicable; `state_adjustment` is refused |
| AZ 2024–2025 | Official-value cases ([AZ record](validation/state-fixtures/AZ-2024-2025.md)); blind derivations of the 2025 senior deduction and post-2011 gains ([record](validation/derivations/az-2025-senior-gains.md)) and of the line 15 and line 30 facts ([record](validation/derivations/az-facts-2024-2025.md)); the printed dependent and family income tax credit tables (`tests/az_140_test.py`) | Prepared itemized amount, other-state bond interest and the taxable part of `schedule_1_income` are required facts. Blind, other and qualifying-parent exemptions, the charitable increase, U.S. obligation interest and Form 301 credits are not computed; see [Arizona](states/AZ.md) |
| NC 2024–2025 | [Independent state returns and child deduction](validation/state-fixtures/NC-2024-2025.md), [ordinary mixed wage/gain across admitted filing statuses](validation/derivations/nc-mixed-gain-status-2024-2025.md), and [state itemization under either federal election](validation/derivations/nc-me-itemized-2024-2025.md) | Married/Sep requires `NC(spouse_claims_itemized_deductions=...)`; nonzero `schedule_1_income`, `tax_exempt_interest` and federal itemized expenses require their North Carolina facts ([North Carolina](states/NC.md)) |
| AK, FL, NV, SD, TN, TX, WA, WY | None needed for state tax: structural checks that state tax is $0 across statuses, years and incomes | These checks cover the income-tax component. Washington's [capital gains excise tax](backends.md#washington-capital-gains-excise-tax) is outside the estimate |

## Returns on OTS

The default sends 2018–2023 returns to OTS; every state OTS covers for
2024–2025 is in graph scope, so those returns reach OTS only under
`backend="ots"` (which refuses Michigan: OTS Michigan applies no personal
exemption). Its evidence is older and mostly federal:

- IRS Direct File scenarios for 2022–2023 ([IRS Validation](irs-validation.md),
  a historical record) and formula-derived bracket checks.
- Independent state derivations exist for some of these states (CA 2024, NC,
  NJ/VA, OH, MA); see the
  [state fixture index](validation/state-fixtures/README.md). Several were
  derived to test the graph backend.
- OTS defects found against the official forms are reported upstream and
  recorded as strict xfails ([upstream reports](upstream-ots-reports.md)). OTS
  also has known mapping bugs in our layer, such as OH status and exemptions, NY
  exemptions and the NC child deduction. Having been the default is not a
  certification.

## Not evidence of correct values

- The compatibility corpus pins every OTS/auto difference to a cited mechanism.
  It is not a tax-law check: both engines can share a defect, and a ledger
  width can hide a smaller error inside it.
- Deep and soak property sweeps found real defects, but monotonicity, parity
  and internal consistency do not establish a dollar value.
- The [browser demo](browser-calculator-contract.md) offers federal-only returns
  and the validated states only; its contract cases still run the graph for
  other states, with an explicit acknowledgment. That shows the graph executes
  and matches the Python runtime there, not that those states are validated.

## Separated parents

For 2024 and 2025 on the graph backend, give `eitc_eligible` for the
other eligibility conditions and `num_eitc_children` for the EIC count.
Each qualifying child must have lived with the filer for more than half
the year. A separate maintenance decree may make the filer unmarried for filing
purposes. Supply the correct status first. Who claims the dependent and who pays household costs do not
decide this test. No qualifying child means no credit on a separate return.

1. Set `apart_last_six_months=True` if the spouses never shared a main
   home from July 1 through December 31. Sharing a home earlier in the
   year is compatible with this answer. The Social Security question
   `lived_with_spouse` covers the entire year.
2. Otherwise pass `apart_last_six_months=False` and answer
   `separation_agreement_or_decree`. Count a written separation agreement,
   a separate maintenance decree or instrument incident to it, or a decree
   requiring support or maintenance payments. Exclude divorce decrees.
3. If the document answer is yes, set `separate_homes_at_year_end` to
   whether the spouses belonged to different households on December 31.

The graph follows [section 32(d)(2)](https://www.law.cornell.edu/uscode/text/26/32)
and [section 121(d)(3)(C)](https://www.law.cornell.edu/uscode/text/26/121).
Publication 596 Rule 3 ([2024, p. 5](https://www.irs.gov/pub/irs-prior/p596--2024.pdf)
and [2025, p. 6](https://www.irs.gov/pub/irs-prior/p596--2025.pdf))
describes the second route more narrowly as legal separation under state
law by written agreement or separate maintenance decree.
`federal.schedule_eic.separate_parent` records the route, a decisive
negative or the next missing fact. The nonjoint income limits apply.
An unanswered question leaves the credit at `None` only if it could be
positive. Federal total tax excludes this refundable credit.

Ohio applies a nonrefundable percentage. Virginia uses Schedule ADJ
line 14 and compares the available credit options. Missouri's opt-in
graph subtracts the credit in calculating its federal tax deduction and
requires an answer where the credit is unresolved. Iowa's reported tax
ends before the refundable credit. State notices can change as well.
