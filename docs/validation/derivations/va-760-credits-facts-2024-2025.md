# Virginia Form 760, 2024-2025: low-income and earned income credits, Schedule 1 income, exempt interest, separate returns

**Evidence kind: independent derivation.** Two open-weight models,
DeepSeek V4.1 Flash (`deepseek-ai/DeepSeek-V4.1-Flash-1017`) and GLM 5.3
Flash (`zai-org/GLM-5.3-Flash`), each derived every scenario alone, in a
sandbox holding only the official documents below and the scenario text: no
repository, no tenforty, no archived answers. Run id
`cold-va-va-credits-20261216T225738Z`, 2026-12-16. The task text
(`task.md`) and both raw submissions are archived in
[`va-760-credits-facts-2024-2025/`](va-760-credits-facts-2024-2025/).
SHA-256 of the raw submissions as the run wrote them: deepseek
`69bd156d17d25beabb9813fc086a10061443ae0acac345dda584167e812445de`, glm
`85cfbfdb2bc93483e0d678a16d35826f62ee04339714a974ac9c8f51619ec363`. The
archived copies differ only by the trailing newline the repository's
end-of-file hook adds: deepseek
`6bf14098fffde891f695ebfa265015f034f609adef2be63ff732d33a58a73204`, glm
`8b06921fd09704165e13a6463e80125c6735e9e11e8239a1904011eb5d4f1a50`.

Every figure used in tests was recomputed by hand from the forms after the
run. The federal earned income credits stated in scenarios E1 and E2 are
published EIC Table rows (Form 1040 instructions, transcribed in
`tests/fixtures/eic_table/`): HoH, two children, $40,000 is $3,316 (2024) and
$3,640 (2025); $20,000 is $6,960 and $7,152.

## Sources (retrieved 2026-12-16)

| Document | URL | SHA-256 |
|---|---|---|
| 2024 Form 760 instructions | https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf | c71985e5d4c92f15cf4c51d5b734549bc7954084a18d7d429ff106d6729097a1 |
| 2025 Form 760 instructions | https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf | 175a71bbdd7a2cc1a5638ab40dbce89a6367cd844e68729359ab93eab2f04d06 |
| 2024 Form 760 | https://www.tax.virginia.gov/sites/default/files/taxforms/individual-income-tax/2024/760-2024.pdf | f1a344624e629ef12d5e931e22576646e706f6a33990b7e1ff5a956b3359b4b1 |
| 2025 Form 760 | https://www.tax.virginia.gov/sites/default/files/taxforms/individual-income-tax/2025/760-2025.pdf | bb271a15f9ad173ed900bb23dc7d154c0cb2056bdd05957fb25e5faedbc27575 |
| 2024 Schedule ADJ | https://www.tax.virginia.gov/sites/default/files/taxforms/individual-income-tax/2024/schedule-adj-2024.pdf | 82099ad7be91d7eb0a89f3a425543f15007ab3ea0367ecf9d8d29969cabf32be |
| 2025 Schedule ADJ | https://www.tax.virginia.gov/sites/default/files/taxforms/individual-income-tax/2025/schedule-adj-2025.pdf | 5184d027e8de44a54d0f6db498fbdf87ddb2da36a2882abb29f060164109cc26 |

## Rules

- Instructions printed p. 24 (both years), Schedule ADJ lines 10-17: the
  Credit for Low-Income Individuals is $300 per personal and dependent
  exemption (line 12 excludes the 65-or-over and blind exemptions) when family
  VAGI is "equal to or less than" the poverty guideline: 2024 $15,060 for one
  exemption, plus $5,380 for each more; 2025 $15,650, plus $5,500. None of the
  credits may be claimed if anyone on the return claims the age deduction or
  the 65-or-over or blind exemption, the subtractions coded 28, 38 or 39, or
  is claimed as another person's dependent. Filing Status 3 must add the
  spouse's VAGI.
- 2024: line 15 is 20% of the federal earned income credit; line 16a is the
  greater of lines 13 and 15; line 16b, 15% of it, is the refundable option;
  line 17 is the lesser of line 16a and Form 760 line 18, or line 16b.
- 2025: lines 15 and 16a are reserved; line 16b is 20%; line 17 is the lesser
  of line 13 and line 18 (less any credit for tax paid to another state), or
  line 16b.
- Both years: "Claim the credit that benefits you the most."
- Instructions pp. 9-10: the age deduction's adjusted federal AGI excludes
  taxable Social Security; a person born on or before January 1, 1939 gets
  $12,000 with no income test.
- Schedule ADJ line 1: interest on other states' obligations is an addition.
- Instructions p. 8: $800 for each 65-or-over box (65 on or before January 1
  of the following year).

## Results

Both models agree on every figure in this table except the two bold ones.
`state_total_tax` is line 18 less line 23 when line 23 is the nonrefundable
option, otherwise line 18.

| Case | Year | L9 | L12 | L15 | L18 | L23 | state_total_tax |
|---|---|---|---|---|---|---|---|
| G1-G3 Single 15,059 / 15,060 / 15,061 | 2024 | wages | 930 | 5,629-5,631 | 151 / 152 / 152 | 151 / 152 / 0 | 0 / 0 / 152 |
| G4-G6 HoH, 1 dep., 20,439 / 20,440 / 20,441 | 2024 | wages | 1,860 | 10,079-10,081 | 374 | 374 / 374 / 0 | 0 / 0 / 374 |
| G7-G9 MFJ, 2 dep., 31,199 / 31,200 / 31,201 | 2024 | wages | 3,720 | 10,479-10,481 | 394 | 394 / 394 / 0 | 0 / 0 / 394 |
| G10-G12 Single 15,649 / 15,650 / 15,651 | 2025 | wages | 930 | 5,969-5,971 | 168 / 169 / 169 | 168 / 169 / 0 | 0 / 0 / 169 |
| G13-G15 HoH, 1 dep., 21,149 / 21,150 / 21,151 | 2025 | wages | 1,860 | 10,539-10,541 | 397 | 397 / 397 / 0 | 0 / 0 / 397 |
| G16-G18 MFJ, 2 dep., 32,149 / 32,150 / 32,151 | 2025 | wages | 3,720 | 10,929-10,931 | 416 / 417 / 417 | 416 / 417 / 0 | 0 / 0 / 417 |
| R1 Single 15,000 | 2024 / 2025 | 15,000 | 930 | 5,570 / 5,320 | 149 / 136 | 149 / 136 | 0 / 0 |
| E1 HoH, 2 ch., 40,000 | 2024 / 2025 | 40,000 | 2,790 | 28,710 / 28,460 | 1,393 / 1,379 | 663 nonrefundable / 728 refundable | 730 / 1,379 |
| E2 HoH, 2 ch., 20,000 | 2024 / 2025 | 20,000 | 2,790 | 8,710 / 8,460 | 306 / 293 | 1,044 / 1,430 refundable | 306 / 293 |
| D1 Single, b. 1955, 26,000 | 2024 / 2025 | 14,000 | **1,730** | 3,770 / 3,520 | 83 / 76 | 0 (age deduction) | 83 / 76 |
| I2 Single, b. 1955, wages 50,000, SS 10,000, VA refund 1,000 | 2024 / 2025 | 39,000 | **1,730** | 28,770 / 28,520 | 1,397 / 1,382 | 0 | 1,397 / 1,382 |
| I3 Single 60,000, exempt interest 3,000 (1,000 Ohio bonds) | 2024 / 2025 | 61,000 | 930 | 51,570 / 51,320 | 2,708 / 2,693 | 0 | 2,708 / 2,693 |
| I4 MFS, b. 1938, 40,000 | 2024 / 2025 | 28,000 | 1,730 | 17,770 / 17,520 | 764 / 750 | 0 | 764 / 750 |

I2: line 4 = 11,000 (adjusted federal AGI 61,000 - 10,000 = 51,000, so
$12,000 less $1,000), line 5 = 10,000, line 6 = 1,000. I3: line 2 =
Schedule ADJ line 1 = 1,000. I4: line 4 = 12,000 with no income test.

## Disagreement and how it was settled

- **D1 and I2, Form 760 line 12, both years.** GLM entered 930, the personal
  exemption only. DeepSeek entered 1,730: $930 plus $800 for the "You 65 or
  over" box. The filer was born March 3, 1955, so was 65 on or before
  January 1 of the following year, which is the test on instructions p. 8
  ("$800 per 65-or-over or blind box"). DeepSeek's reading is the one the
  page states; its lines 15, 16 and 18 follow from it (GLM's 107/100 and
  1,443/1,428 are the same arithmetic without the $800). The hand
  recomputation agrees with DeepSeek, and the tests use those figures.
- Otherwise the submissions differ only in how they name or omit reporting
  keys (for example `schedule_adj_line_10` against `adj_line_10`, or no key
  where a line is 0); the values agree.

## Hand check (2024 E2, the refundable case)

L15 = 20,000 - 8,500 - 2,790 = 8,710; L16 = $120 + 5% x 3,710 = 305.50,
rounded 306. ADJ line 13 = 3 x $300 = 900 (20,000 <= 25,820); line 14 =
6,960; line 15 = 1,392; line 16a = 1,392; nonrefundable option =
min(1,392, 306) = 306; line 16b = 1,044. 1,044 > 306, so line 17 = 1,044
refundable, and the tax after nonrefundable credits is line 18, 306.
