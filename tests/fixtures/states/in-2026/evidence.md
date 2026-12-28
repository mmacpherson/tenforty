# Indiana resident return evidence, 2026

Independent derivation `aqx-2026-state-in` from official forms without repository
access, retrieved 2026-12-28. [cases.csv](cases.csv) contains 77 rows and
137 columns. SHA-256 is `d197543767b91643626167d89353a068ddce0a20b22b3c2df55565cdf2c37277`.
Verification checked 17 source hashes, 91 quoted rules and 83 hand checks and
rebuilt the file byte for byte. Blank lines have no entry. The line maps compare
entered amounts after converting to float once, including explicit zeros.

## Household

The cases use Indiana wages, full-year residents and January 1 home counties.
All taxpayers have valid SSNs and qualify for the federal standard deduction.
Separate filers lived together. The surviving spouse gets the Indiana single
exemption. No withholding, other payments, use tax, other-state credit or
penalty applies. The $999 and $1,000 cases file for the refundable EIC only.
Page 6 does not resolve the filing requirement at equality.

## Sources and arithmetic

Use the September 2026 revisions on the [DOR index](https://secure.in.gov/dor/tax-forms/individual/current/).
The [IT-40 booklet](https://forms.in.gov/Download.aspx?id=17336), page 5,
requires whole-dollar entries, rounding halves up. The printed rates and
county codes come from the return and CT-40 chart.

- [IT-40](https://forms.in.gov/Download.aspx?id=17294) starts with
  [federal AGI](https://www.irs.gov/pub/irs-pdf/f1040.pdf), 11a.
  [Schedule 1](https://forms.in.gov/Download.aspx?id=17309), line 3 and
  page 12, adds Ohio interest only for obligations acquired after 2011.
  The eight alternatives specify acquisition separately. The control with
  the acquisition period removed must refuse. Indiana bond interest stays
  exempt but contributes to the federal Social Security worksheet.
- [Schedule 2](https://forms.in.gov/Download.aspx?id=17310) lines 1, 2,
  4 and 5 deduct rent up to $3,000, homeowner taxes up to $2,500 (limits
  halved for separate filers), Treasury interest and taxable Social Security.
  For unemployment (page 19), subtract half of positive excess AGI over
  $12,000 ($18,000 joint, zero separate living together) from compensation,
  flooring at zero.
- [Schedule 3](https://forms.in.gov/Download.aspx?id=17311) and
  [IN-DEP](https://forms.in.gov/Download.aspx?id=17327), page 26, allow
  $1,000 per filer and dependent. Add $1,500 for E and another $1,500 for F.
  The eight-year-old has E only. The October newborn qualifies for both.
  Age and blindness each add $1,000. Each spouse 65 or older adds $500
  when federal AGI is strictly below $40,000 ($20,000 separate).
- IT-40 line 8 uses 2.95% of positive line 7. For
  [CT-40](https://forms.in.gov/Download.aspx?id=17279), pages 51–53,
  county 49 Marion uses 2.02% and county 29 Hamilton uses 1.1%. January 1
  fixes residence. The chart gives no statutory effective date. Work county
  does not determine these resident rates. Same-county couples use one
  column even without a wage split. Different counties require both residence
  codes and split wages. Each spouse keeps personal exemptions. In the two
  child cases the higher-rate Marion column can absorb both dependent
  exemptions. The spouse's Treasury interest and deduction cancel. A
  negative-column transfer requires an explicit election. Both choices are
  tested against the independent alternatives. Sum the two rounded taxes.
- [IN-EIC](https://forms.in.gov/Download.aspx?id=17286) and
  [Schedule 5](https://forms.in.gov/Download.aspx?id=17313), line 6,
  transfer 10% of federal EIC below $70,244 AGI. Subtract refundable credits
  from combined state and county liability. No case reaches the elderly
  credit or a [Schedule 6](https://forms.in.gov/Download.aspx?id=17314) offset.

## Provisional amounts

The [November 24 federal instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
are a draft. The independent derivation uses the EIC table on page 53 in
13 returns and the Social Security worksheet on page 35 in six. The test IDs
mark these returns. Exclude the provisional cells from readiness evidence.
Schedule 2 line 5 removes the same taxable benefits included in IT-40 line 1.
In those six cases unemployment deductions are unchanged, so the tax from
line 7 onward does not depend on that worksheet. No new public route is open.

## Two-county limits

This slice cannot count toward Indiana readiness. It covers full-year county residents of Marion and Hamilton only. The other 90 counties, county-of-work rule for non-county residents, unified elderly credit, Schedule 6 credits, non-child dependents and part-year returns remain outside scope.

The adapter requires the qualifying child count separately and supports up to two children including at most one first-year child. For different January counties it requires wages split by owner. Only qualifying Treasury interest may accompany wages because it cancels in the same column. Other income, housing deductions and a Marion column too small for the child exemptions require further allocation evidence. The single-column bank interest check and the spouse blindness check are structural tests only.
