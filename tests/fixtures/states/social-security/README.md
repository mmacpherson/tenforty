# Taxable Social Security, 2024 and 2025

These are **independent derivations**. The two derivations for each region
used the same household request and separate readings of official sources.
The identifiers are aqx-ss-a-west and aqx-ss-b-west (AZ, CA, OR) and
aqx-ss-a-east and aqx-ss-b-east (ME, NC, VA), and
aqx-ss-a-midwest and aqx-ss-b-midwest (IL, IN, OH). The source logs date retrieval
to December 31, 2026 UTC. Each gzip file contains the unchanged CSV for
one derivation and state. The test pins its decompressed SHA-256 and row
count. Use the case ID within that file. Shared households occur in both.

The first comparisons used 9a7685ee for the West and East and
7990a618 for the Midwest. Arizona's two revised sets include
the retroactive 2025 senior deduction documented in the
[Arizona derivation](../../../../docs/validation/derivations/az-2025-senior-gains.md).
The benefits subtraction itself was unchanged.

## What is compared

The inputs identify recipients, filing status, ages, wages, gross benefits,
other income and, where applicable, itemized expenses. Age 64 uses the
birthday after January 1, a separate filer lived apart and the spouse
took the standard deduction. Maine uses the one-exemption separate reading.
Virginia surviving spouses use status 1. On these joint returns the second
spouse has no income. A California Treasury subtraction is explicitly
net of benefits. North Carolina limits mortgage interest plus property
tax to $20,000 before gifts.

Both years use the Social Security Benefits Worksheet for Form 1040
line 6b ([2024](https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf),
[2025](https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf)).
Compare that entry and the state benefit subtraction in whole dollars.
Where the graph reports only a total, isolate the component by removing
the other entries from the observed total. The expected component is
always the independent state line. Blank cells provide no evidence.
For downstream checks use taxable income and tax after nonrefundable
credits, before payments, subject to the differences below.

| State and sources | State line | Populated comparisons A / B |
|---|---|---|
| [Arizona](../../../../docs/states/AZ.md) | 140 line 30 | 364 / 358 |
| [California](../../../../docs/states/CA.md) | Schedule CA Part I A line 6, column B | 390 / 376 |
| [Oregon](../../../../docs/states/OR.md) | OR-40 line 11 | 436 / 439 |
| [Maine](../../../../docs/states/ME.md) | Schedule 1S line 3 | 292 / 364 |
| [North Carolina](../../../../docs/states/NC.md) | Schedule S line 19 | 308 / 336 |
| [Virginia](../../../../docs/states/VA.md) | 760 line 5 | 314 / 312 |
| [Illinois](../../../../docs/states/IL.md) | IL-1040 line 5, benefits only | 342 / 371 |
| [Indiana](../../../../docs/states/IN.md) | Schedule 2 line 5 | 364 / 392 |
| [Ohio](../../../../docs/states/OH.md) | Schedule of Adjustments line 16 | 360 / 412 |

## Limits of the comparison

- Illinois A reports the benefit portion in whole dollars. Round B's
  exact memo to the nearest dollar, halves up, for the same entry.
  Stop there for IRA and pension rows because both sets also subtract
  distributions. Only A supplies the dependent exemption for 40 returns
  in 2024. Compare line 19 wherever available.
- Indiana uses Marion County (49) and the ordinary additional child
  exemption, with no first-year claim. Compare line 5 less line 6 with
  signed line 7. The estimate floors this at zero for both reported
  income fields. Check lines 8 and 9 and their sum on line 11.
- Ohio compares tax after credits on line 10. A shows credits used
  and B shows them before the tax limit. Only the first spouse has
  earnings. The age-70 recipient took the distributions on account of
  retirement. The qualifying children meet the EIC tests. Childless
  filers are outside the age range or file separately.

- A leaves 46 Maine and two Virginia benefit entries blank. Virginia's 40
  separate filers in each set need a combined age worksheet outside the
  estimate. Check the named refusal on those returns.
- Treasury interest cannot be identified on most of these returns. Check
  only the benefit transfer there. California can take the amount in
  column B. Maine pension and IRA examples include a separate line 4
  deduction outside the estimate, so stop at the benefits line there too.
- Arizona takes the larger standard deduction for the itemizing couples.
  A forces itemizing and B includes a charitable amount the graph does
  not model. Stop before deductions. Where the gain's purchase date
  leaves the Arizona result open, leave the blank entries uncompared.
- North Carolina reports negative line 14 as zero for taxable income. For
  joint itemizers check the available standard deduction alternative.
- Maine's 2025 booklet gives zero tax for the first $50 band. The separate
  table gives $3 in its first $100 band. Use the booklet reading at zero
  (B) and retain the competing figures at taxable income of $1 and $2 in
  B as contrasts. See the [table derivation](../../../../docs/validation/derivations/me-tax-table-2024-2025.md).
  A's 2024 deduction phaseout at $200,000 of wages rounds at a different
  step. Compare the tax there, which agrees.
- Virginia uses the rate schedule, permitted alongside the table by
  both Form 760 instruction booklets on page 13, line 16. Compare the
  age deduction and schedule tax on the age route. The table differs
  by $1 on some rows. Joint allowances of $23,999 and $1 are split into
  two separately rounded whole-dollar boxes in the estimate. The sets
  preserve the total. Compare the tax, which agrees by schedule.
  Where the evidence selects a credit instead, use only the stated
  alternative age result if present.

Other columns document the input assumptions, intermediate worksheets,
method choices and alternatives. They are not separate assertions of
federal tax, distribution exclusions, individual credits, refunds or
settlement. The rows test the transfer and the specified downstream
figures, without inferring those other provisions from a matching total.
