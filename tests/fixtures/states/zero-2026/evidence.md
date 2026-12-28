# Individual income tax, 2026

The controls in `tests/development_zero_states_test.py` use full-year resident
individuals with no income sourced elsewhere. The state amount is individual
income tax only. State AGI and taxable income are inapplicable and represented
by zero, and the state bracket and effective rate are unset. The combined
total includes the state income tax output.

## Scope of the controls

Each single filer earns 65,000. Each joint filer earns 45,000 per spouse.
Each variation starts from that wage baseline. The filer owns any business.
The Nevada overtime amount is part of wages. The Alaska dividend is a
payment reported through the Schedule 1 aggregate
([2026 Schedule 1, line 8g](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf)).
The private aggregate preserves the federal income contribution without
identifying the payment on a separate output line. The independent controls
include $1,000 plus $200 energy relief per eligible spouse from
[enacted HB 263](https://www.akleg.gov/PDF/34/Bills/HB0263Z.PDF), pages
83 and 85. The PFD Division did not confirm the amount. It is an input,
separate from the state's income tax disposition.

The federal comparisons are structural. Every federal field must match a
fresh federal-only run, including SE tax and QBI, and the state output must
be read by its own mapped name. These comparisons supply no federal expected
tax amounts. Mixed-year batches also replay released controls through the
existing API. The private inverse search supports federal-only requests.

## Authority

Official scope references checked 2026-12-28 UTC. Independent derivation
`aqx-2026-state-zero` used the sources below without tax software or
repository access. The [50 full-year cases](cases.csv) were rebuilt
byte for byte with 37 source files, 52 quotations and 73 hand checks.
SHA-256 `de722749a1f8fc6aeb1c28d53f957515f40f034d569af25a2cfc202577ab7703`.
The tests compare the tax and filing declarations with the first two
disposition fields and read the amount due from the exact state node.
The only excise check is whether the result carries a disclosure.

| State | Source and scope |
|---|---|
| AK | [AS 43.20.012(a)(1)](https://www.akleg.gov/basis/statutes.asp?media=print&secStart=43.20.010&secEnd=43.20.021) exempts individuals. Subsection (b) allows optional credit claims. The tax and PFD sites refused downloads. The interest and Permanent Fund dividend controls retain their federal treatment. |
| FL | [Revenue FAQ 1466](https://floridarevenue.com/faq/Pages/FAQDetails.aspx?FAQID=1466), personal income tax filing. A sole proprietor's profit belongs to the individual. A corporate return would require a separate analysis. |
| NV | [Nevada Constitution, article 10 §1(9)](https://www.leg.state.nv.us/Const/NVConst.html) and [Department of Taxation](https://tax.nv.gov/about-nevada-department-of-taxation/income-tax-in-nevada/). Sole proprietors have at most $4 million in Nevada gross revenue, the [Commerce Tax threshold](https://tax.nv.gov/tax-types/commerce-tax/). Employer payroll levies are outside scope. |
| SD | [Department of Revenue, Income Tax](https://dor.sd.gov/individuals/taxes/). The page is undated and the derivation cites no statute for SD. Dividends and gains belong to a resident individual. Financial institution taxes are outside this scope. |
| TN | [Department of Revenue, Hall income tax](https://www.tn.gov/revenue/taxes/hall-income-tax.html). Repeal applies to periods starting January 1, 2021 and later, including the interest and dividend control. |
| TX | [Texas Constitution, article VIII §§24-a and 24-b](https://tcss.legis.texas.gov/resources/CN/pdf/CN.8.pdf) and [Comptroller, taxable entities](https://comptroller.texas.gov/taxes/franchise/faq/taxable-entities.php), sole proprietorships. The resident's rental and unincorporated business amounts are personal. No LLC or franchise calculation is assumed. |
| WA | [Revenue, income tax](https://dor.wa.gov/taxes-rates/income-tax), effective January 1, 2028. The separate [capital gains excise test](https://dor.wa.gov/taxes-rates/other-taxes/capital-gains-tax/do-you-owe-capital-gains-tax) depends on asset, domicile, allocation and deduction facts. Business and occupation tax is outside scope. |
| WY | [Wyoming Statutes, title 39](https://wyoleg.gov/statutes/compress/title39.pdf), §§39-7-101 and 39-12-101. The former provision was repealed. The latter preempts local income taxation without imposing a state levy. |

A positive federal long-term gain on a Washington return carries
`wa.capital_gains_excise_tax_not_included` even at one cent. A short-term
gain alone does not trigger the record. No excise amount is inferred from
that trigger or included in either total.

See the [Washington controls and limits](../../../../docs/validation/state-fixtures/wa-2026.md) for the excise calculation and payroll exclusions.
