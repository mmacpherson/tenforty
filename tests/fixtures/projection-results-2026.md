# Federal scalar projection checks

The 2026 projection uses the released `InterpretedTaxReturn` schema.
The denominator is the 3,933 reached scalar estimates in the projection
replay. Counts describe availability of independent checks, including
explicit zeros. A blank worksheet line is skipped. Other replay outcomes,
including partial returns with unclassified earnings, keep their own labels.

| Field | Federal result and independent check | Rows checked |
| --- | --- | ---: |
| total_tax | Form 1040 line 24a | 3,933 |
| federal_total_tax | Form 1040 line 24a | 3,933 |
| federal_adjusted_gross_income | Form 1040 line 11a | 3,933 |
| federal_taxable_income | Form 1040 line 15 | 3,933 |
| federal_tax_bracket | Ordinary schedule percentage at line 15 | 3,933 |
| federal_effective_tax_rate | 100 × 24a / 15, undetermined at zero taxable income with `federal.form_1040.line_15.effective_rate` | 3,933 |
| federal_income_tax | Form 1040 line 22 directly, including AMT after credits | 3,892 |
| federal_amt | Schedule 2 line 2 or Form 6251 line 11 | 3,892 |
| federal_additional_medicare_tax | Schedule 2 lines 17b + 11 or Form 8959 lines 12 + 18 | 3,491 |
| federal_child_tax_credit | Form 1040 line 19 including other dependents | 3,055 |
| federal_qbi_deduction | Form 1040 line 13b | 2,733 |
| federal_se_tax | Schedule 2 line 4 | 2,502 |
| federal_niit | Schedule 2 line 6 or Form 8960 line 17 | 2,363 |
| federal_earned_income_credit | Form 1040 line 27a when determined, otherwise undetermined with `federal.form_1040.line_27a.missing_eligibility_or_count` or `federal.schedule_eic.separate_parent` | 1,301 |
| state_adjusted_gross_income | Federal-only schema default 0 | structural |
| state_taxable_income | Federal-only schema default 0 | structural |
| state_total_tax | Federal-only schema default 0 | structural |
| state_tax_bracket | Inapplicable, None | structural |
| state_effective_tax_rate | Inapplicable, None | structural |
| assumptions | Ordered tuple of unique Assumption records, checked through JSON | structural |

State computations refuse at `state`, `state_facts` or `state_adjustment`.
The state defaults represent no state selected. Supplying either EIC argument requests a determination. A missing answer is identified by input path. When both are omitted the output stays undetermined without a record. Unclassified other earnings instead use `federal.form_1040.line_27a.unclassified_earnings`. A known exclusion gives zero.

## Evidence

The independent cases retain their respective evidence notes, draft flags,
retrieval dates and rounding rules in the 2026 fixture directories selected by
`projection_replay.replay`. Only primary readings enter this check. For the
[2026 Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) Medicare
transfers, Form 8959 line 7 also suffices for the wage amount when there is no
railroad compensation. Without a business the SE component is zero. Use
fractions for the fixture arithmetic, including effective percentages. The
existing absolute 1e-8 allowance covers the final binary64 conversions, the
sum of the two converted Medicare amounts and fixture decimals printed to
ten places.

The additional schedule checks are independent derivations for this replay
(2026-12-28 UTC) from [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf),
sections 4.01 and 4.03. Select the first upper endpoint at least as large
as fixture line 15 in tables 1–4, using the joint schedule for a surviving
spouse and the first bracket at zero. This field reports a percentage.
For the Single rate test, 65,550 less 16,100 gives 49,450 of ordinary
income, the top of the zero-rate gain band. Increasing wages displaces
no more zero-rate gains. The planning tangent is the 12% ordinary rate,
expressed as 0.12. Smooth-segment differences and cross-year record
comparisons test wiring only.

## Activation

In src, route admitted years and states in core and the graph backend,
package the validated graph and its mappings, and bind the projection's
omission rules, typed records and exact output nodes there. Retain the
released result type. Use the exact runtime's planning rate for 2026
with the composed seeds and the same preparation as values. Preserve the
separate released-year rate paths. Switch the private tests to those
production entry points and rerun the installed-package checks.

A rate is conditional on the admitted facts and follows the graph's
planning conventions at table rows, rounding steps and cliffs. Unknown
outputs or unavailable scalar directions refuse by name. In the multi-axis
result an unavailable direction is None. A value alone does not establish
every direction, for example an increase in wages on a split return may
require previously omitted covered wages.
