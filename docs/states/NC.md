# North Carolina (Form D-400 and Schedule S, 2024 and 2025)

Graph computes North Carolina Form D-400 for full-year residents in 2024 and
2025, and the default, `backend="auto"`, sends these returns to graph. OTS computes 2023.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on D-400 Schedule S line 19.
See the [2024 instructions](https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open)
and [2025 instructions](https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open).

## Quick start

Use this for a full-year North Carolina resident. North Carolina has no city or
county income tax; `state_total_tax` is Form D-400 line 15 before line 16
credits.

If you claim dependents, pass `num_ctc_dependents` explicitly (`0` if none are
qualifying children under 17 for the federal child tax credit) — omitting it
treats every dependent as a qualifying child for D-400 line 10b:

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="NC",
    filing_status="Single",
    num_dependents=1,
    num_ctc_dependents=0,
    w2_income=30_000,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

For Married Filing Separately, you must also pass
`state_facts=state_facts.NC(spouse_claims_itemized_deductions=...)`; see
[Required facts](#required-facts).

## What each result means

| Result field | Form D-400 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 6, federal adjusted gross income | not a tax |
| `state_taxable_income` | Line 14: line 6 plus Schedule S additions (line 7), less Schedule S deductions (line 9), the child deduction (line 10b) and the N.C. standard or itemized deduction (line 11), never below 0 | not a tax |
| `state_total_tax` | Line 15: line 14 × the flat rate, rounded to whole dollars | Before line 16 tax credits (Form D-400TC, including the credit for tax paid to other states), none of which is a public input. North Carolina has no credit the inputs determine |

North Carolina has no adjusted gross income line, so
`state_adjusted_gross_income` is line 6, federal AGI, unchanged; Schedule S
additions and deductions show only in `state_taxable_income` (review
decision, 2026-12-18).

The rate is 4.5% for 2024 and 4.25% for 2025 (D-401 p. 14, line 15). Every
amount is a whole dollar, 50 cents and over rounded up (D-401 p. 4). North
Carolina starts from federal adjusted gross income, so wages are federal W-2
box 1 and a federal capital loss, carryover included, is already in it; there
is no W-2 box 16 adjustment and no separate capital loss rule. For 2025 North
Carolina does not conform to the federal Schedule 1-A deductions (tips,
overtime, car loan interest, senior), and none is taken (D-401 p. 17).

North Carolina has no city or county income tax; `state_total_tax` is the
whole North Carolina income tax.

Line 14 can be negative on the form (D-401 p. 14, "fill in the circle"), and
line 15 is then 0. `state_taxable_income` reports such a line 14 as 0; the
tax is the same (the maintainer, 2026-10-02, tenforty-r91.7).

Line 10b, the child deduction, is the number of qualifying children for whom
a federal child tax credit was allowed (line 10a) times the amount from the
Child Deduction Table for the filing status and federal AGI: $3,000 per child
up to $20,000 (single), $30,000 (head of household) or $40,000 (joint or
qualifying surviving spouse), falling by $500 per step to $0 above $70,000,
$105,000 or $140,000 (D-401 p. 13). Line 10a is `num_ctc_dependents`, which
defaults to `num_dependents` (see Known gaps). Line 11 has no extra amount for
age 65 or blindness (D-401 p. 14), so `filer_65_or_older`,
`spouse_65_or_older`, `filer_blind` and `spouse_blind` do not change North
Carolina tax and record nothing (2023 on OTS too; the 2023 D-401 p. 14
says the same).

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.NC(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Schedule S line 1 adds interest on other states' obligations, including exempt-interest dividends not from North Carolina obligations (D-401 p. 17). The federal amount does not say which bonds paid it. Give the other-state part; 0 is valid; it cannot exceed `tax_exempt_interest`. |
| `state_facts.NC(taxable_other_income=...)` | `schedule_1_income` is nonzero | Schedule S deducts state and local income tax refunds (line 17) and taxable Social Security and railroad retirement benefits (line 19), D-401 p. 18. Give the part North Carolina taxes; 0 is valid; it cannot be negative or exceed a positive `schedule_1_income`. The rest is deducted on line 9. Unemployment compensation and gambling winnings stay taxed. |
| `state_facts.NC(spouse_claims_itemized_deductions=...)` | Every Married/Sep return | The D-401 Standard Deduction Chart (p. 14, 2024 and 2025) gives a separate filer $12,750 "If spouse does not claim itemized deductions" and 0 "If spouse claims itemized deductions", and 0 to anyone "not eligible for the federal standard deduction", which a separate filer is when the spouse itemizes on the federal return (IRC 63(c)(6)(A)). Pass True if the spouse itemizes on either the N.C. or the federal return, False if on neither; False is valid. True makes line 11 your N.C. itemized deductions (`itemized_deductions`, 0 when absent). If the spouse itemizes federally, also pass `standard_or_itemized="Itemized"` for your federal return. |
| `state_facts.NC(itemized_deductions=...)` | The return has federal itemized expenses (`federal_itemized`, `itemized_deductions` or `state_and_local_taxes`), under either federal election | Line 11 takes North Carolina's own Schedule A line 10 (mortgage interest and property taxes together at most $20,000, charitable contributions, medical expenses over 7.5% of AGI, claim-of-right repayments; no state income or sales tax). The larger of it and the N.C. standard deduction is taken. An explicit 0 leaves only the available standard deduction, which is zero if the spouse itemizes. A return with no federal itemized expenses may still pass it. |

A missing one raises `UnsupportedInputError` naming the field, why it is
needed, and that 0 (or False) is valid. The married-filing-separately fact
has no default (the maintainer, 2026-12-19): the two cases differ by up to
$12,750 of taxable income, about $574 (2024) or $542 (2025) of tax, and
nothing else in the inputs says which applies.

## Optional facts

None.

## Assumptions reported

- `nc.itemized_deductions.zero_assumed` (graph, married filing separately).
  When the spouse itemizes on the North Carolina or federal return
  (`spouse_claims_itemized_deductions=True`), the standard deduction is
  unavailable. If you omit your own itemized amount, the estimate uses zero
  on Form D-400 line 11. Pass
  `state_facts.NC(spouse_claims_itemized_deductions=True, itemized_deductions=...)`
  with your amount. An explicit zero clears the record.

Each appears in `result.assumptions` only where it can change the result.

- `nc.schedule_s.line_18.us_obligation_interest_taxed` (OTS and graph,
  2023-2025): on a return with `taxable_interest` or `ordinary_dividends`,
  none of it is taken as interest on U.S. obligations, which Schedule S
  line 18 deducts (see Known gaps).
- `nc.schedule_s.part_b.ots_other_income_taxed` (OTS only): OTS taxes all
  of `schedule_1_income`; the graph deducts the part outside
  `taxable_other_income`.
- `nc.d400.line_11.ots_separate_standard_deduction` (OTS only, every
  married-filing-separately return, every year): OTS has no input for the
  spouse's itemizing and always takes the N.C. standard deduction, so where
  the spouse itemizes on either return OTS understates taxable income by up
  to the standard deduction. The graph computes both cases from the fact.
- `state.tax_exempt_interest.not_added` (OTS only): OTS does not add
  `tax_exempt_interest` to North Carolina income. Graph requires the fact
  instead.

## Inputs refused or not read

- `tax_exempt_interest` is refused without `taxable_exempt_interest`, and
  `schedule_1_income` without `taxable_other_income`. A part above the
  federal amount (or nonzero when `schedule_1_income` is not positive) is
  refused.
- Federal itemized expenses are refused without `itemized_deductions`.
- Married filing separately without `spouse_claims_itemized_deductions` is
  refused on the graph, naming the fact (see Required facts).
- OTS (2023, or `backend="ots"`) refuses `num_dependents` when any dependent
  is a child-tax-credit child (`num_ctc_dependents`, or `num_dependents` when
  that is unset): the OTS map does not pass line 10a, so earlier releases
  computed no child deduction and overstated tax by up to $142.50 per child
  for 2023 (tenforty-r91.12). Pass `num_ctc_dependents=0` if no dependent
  qualifies. OTS also refuses federal itemized expenses (tenforty-r91.17).
- `filer_65_or_older` and `spouse_65_or_older` are read but change nothing,
  as the form directs.
- Schedule S lines 2-15 and 20-40 other than the facts above, and the
  payment and credit lines, are raw graph inputs only (`nc_d400_L7`,
  `nc_d400_L8`, `nc_d400_L13` to `nc_d400_L15`; the raw node names follow an
  older line layout).

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **U.S. obligation interest** (Schedule S line 18; tenforty-s48h.91).
  Treasury and savings-bond interest in `taxable_interest`, and fund
  dividends from it, is taxed; North Carolina deducts it. Tax is too high by
  4.5% (2024) or 4.25% (2025) of that interest, $45 or $42.50 per $1,000.
  Reported, as above.
- **Child-tax-credit children default to `num_dependents`**
  (tenforty-s48h.106). When `num_ctc_dependents` is unset, every dependent
  counts on line 10a. A dependent 17 or older, without an SSN, or a
  qualifying relative gets no North Carolina child deduction; counting one
  understates tax by up to $135 (2024) or $127.50 (2025) per dependent. Not
  reported yet; pass `num_ctc_dependents`.
- **Credit for tax paid to other states** (D-400TC line 7a;
  tenforty-s48h.93). Not computed; up to the North Carolina tax on the income
  taxed elsewhere.
- **Retirement deductions** (Schedule S lines 20 and 21: Bailey
  government retirement and uniformed services retirement). tenforty has no
  pension input (tenforty-80s.1); such income placed in `schedule_1_income`
  is deducted only through `taxable_other_income`. Up to 4.5% or 4.25% of the
  benefit.
- **Other Schedule S items** (bonus depreciation and section 179 add-backs,
  NC net operating loss, taxed pass-through entity income, and the rest) are
  raw graph inputs only; each moves tax by the flat rate on its amount.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Line 10 child deduction | Refused when there are child-tax-credit children (before: silently 0) | Computed | D-401 p. 13 (`tests/ots_state_gaps_test.py`, tenforty-r91.12) |
| Negative line 14 | Carried into a negative line 15 tax ([upstream report 6](../upstream-ots-reports.md#6-nc-d-400-line-15-can-go-negative-finding-nc-ots-negative-tax)) | Tax 0; `state_taxable_income` 0 | D-400 line 15 "If zero or less, enter a zero" |
| `state_taxable_income` below 0 | Negative | 0 | tenforty-r91.7 |
| Line 15 | Cents | Whole dollars, half up | D-401 p. 4 |
| `tax_exempt_interest` | Not added, reported | Read with the required fact | Schedule S line 1 |
| `schedule_1_income` | Taxed in full, reported | Read with the required fact | Schedule S lines 17 and 19 |
| Line 11 with federal itemized expenses | Refused (tenforty-r91.17) | Required North Carolina amount | D-401 p. 14 |
| Married/Sep standard deduction | Always $12,750 (2024-2025), reported | 0 when the spouse itemizes on either return, from the required fact | D-401 p. 14 chart |

## Decisions

1. **`state_adjusted_gross_income` is line 6, federal AGI** (review decision,
   2026-12-18): North Carolina has no adjusted gross income line.
2. **`state_taxable_income` floors line 14 at 0** (the maintainer,
   2026-10-02, tenforty-r91.7); the tax is unchanged.
3. **Tax-exempt interest and Schedule 1 income need the North Carolina part**
   (review decision, 2026-12-18; Schedule S lines 1, 17 and 19). The names
   and condition ids match the other states.
4. **U.S. obligation interest is taxed and reported** on both engines until
   an input exists (review decision, 2026-12-18; tenforty-s48h.91).
5. **OTS refuses child-tax-credit children instead of dropping them**
   (review decision, 2026-12-18; tenforty-r91.12). The map is ours; the fix
   is to pass line 10a, which then meets the OTS child table typo in
   upstream report 6.
6. **Line 10a is `num_ctc_dependents`** (review decision, 2026-12-18; D-401
   p. 13: children "for whom you were allowed a federal child tax credit");
   the silent fallback to `num_dependents` is a known gap (tenforty-s48h.106),
   fixed globally rather than for North Carolina.
7. **The larger of N.C. itemized and standard deductions is taken**
   (D-401 p. 14: "In most cases, your state income tax will be less if you
   take the larger").
8. **Married filing separately computes on the graph with one required
   fact** (the maintainer, 2026-12-19, tenforty-nbkr): whether the spouse
   itemizes on the N.C. or the federal return. The two conditions on the
   chart lead to the same 0 standard deduction, so one fact is all the form
   needs. Other causes of federal standard-deduction ineligibility
   (nonresident or dual-status alien, a short tax year) are not inputs for
   any status; they are rare and not reported.

Evidence: [base returns and child deduction derivation](../validation/derivations/nc-2024-2025.md),
[Schedule S facts derivation](../validation/derivations/nc-facts-2024-2025.md),
[official-value fixtures](../validation/state-fixtures/NC-2024-2025.md).
