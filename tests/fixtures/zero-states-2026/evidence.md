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
hypothetical 1,000 payment reported through the Schedule 1 aggregate
([2026 Schedule 1, line 8g](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf)).
The private aggregate preserves the federal income contribution without
identifying the payment on a separate output line.

The federal comparisons are structural. Every federal field must match a
fresh federal-only run, including SE tax and QBI, and the state output must
be read by its own mapped name. These comparisons supply no federal expected
tax amounts. Mixed-year batches also replay released controls through the
existing API. The private inverse search supports federal-only requests.

## Authority

Official scope references checked 2026-12-28 UTC. The tests exercise the
declared zero contribution as a routing invariant. Independent disposition
of the controls is pending. No excise or whole-return values are used as
expectations.

| State | Source and scope |
|---|---|
| AK | [Alaska Tax Facts](https://www.commerce.alaska.gov/web/dcra/officeofthestateassessor/alaskataxfacts), state tax overview. The interest and Permanent Fund dividend controls retain their federal treatment. |
| FL | [Revenue FAQ 1466](https://floridarevenue.com/faq/Pages/FAQDetails.aspx?FAQID=1466), personal income tax filing. A sole proprietor's profit belongs to the individual. A corporate return would require a separate analysis. |
| NV | [Nevada Constitution, article 10 §1(9)](https://www.leg.state.nv.us/Const/NVConst.html) and [Department of Taxation](https://tax.nv.gov/about-nevada-department-of-taxation/income-tax-in-nevada/). The individual scope excludes Commerce Tax and employer payroll levies. |
| SD | [Department of Revenue, Income Tax](https://dor.sd.gov/individuals/taxes/). Dividends and gains belong to a resident individual. Financial institution taxes are outside this scope. |
| TN | [Department of Revenue, Hall income tax](https://www.tn.gov/revenue/taxes/hall-income-tax.html.html). Repeal applies to periods starting January 1, 2021 and later, including the interest and dividend control. |
| TX | [Texas Constitution, article VIII §24-a](https://tcss.legis.texas.gov/resources/CN/htm/CN.8.htm) and [Comptroller, taxable entities](https://comptroller.texas.gov/taxes/franchise/faq/taxable-entities.php), sole proprietorships. The resident's rental and unincorporated business amounts are personal. No LLC or franchise calculation is assumed. |
| WA | [Revenue, income tax](https://dor.wa.gov/taxes-rates/income-tax), effective January 1, 2028. The separate [capital gains excise test](https://dor.wa.gov/taxes-rates/other-taxes/capital-gains-tax/do-you-owe-capital-gains-tax) depends on asset, domicile, allocation and deduction facts. Business and occupation tax is outside scope. |
| WY | [Wyoming Statutes, title 39](https://wyoleg.gov/statutes/compress/title39.pdf), §§39-7-101 and 39-12-101. The former provision was repealed. The latter preempts local income taxation without imposing a state levy. |

A positive federal long-term gain on a Washington return carries
`wa.capital_gains_excise_tax_not_included` even at one cent. A short-term
gain alone does not trigger the record. No excise amount is inferred from
that trigger or included in either total.
