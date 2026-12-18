# Indiana IT-40, 2024-2025: county tax (Schedule CT-40), Schedule 1 line 3 and Schedule 2 lines 1, 2, 3 and 5

**Evidence kind: independent derivation**, resting on **published table rows**
for the county rates. Two open-weight models, DeepSeek V4.1 Flash
(`deepseek-ai/DeepSeek-V4.1-Flash-1017`) and GLM 5.3 Flash
(`zai-org/GLM-5.3-Flash`), each derived every scenario alone, in a sandbox
holding only the official documents below and the scenario text: no
repository, no tenforty, no archived answers. Run id
`cold-in-in-nosurprise2-20261218T190209Z`, 2026-12-18. The task text
(`task.md`) and both raw submissions are archived in
[`in-it40-county-schedules-2024-2025/`](in-it40-county-schedules-2024-2025/).
SHA-256 of the raw submissions as the run wrote them: deepseek
`5bed911658a1a5b1269c697e2f4fc50922d03489ffd0582aa89f4cf05b10ffa8`, glm
`3496a1067326e7b67dde859896b29ed52a7f48adcfc2fa290bcc958485b52448`. The
archived copies differ only by the trailing newline the repository's
end-of-file hook adds: deepseek
`cbd8d464a40695383e32b239d113f629baeb1695be2f44eda10b983aca386ba1`, glm
`4ec4a90263de812c803d7fdcea942a26e0c06bec0c2a9b8a0b8df96f832a255c`.

An earlier run the same day (`cold-in-in-nosurprise-20261218T183332Z`) had
only the CT-40 and Schedule 1 and 2 files, not Form IT-40, Schedule 3 or the
booklets. GLM declined to fill the lines those files settle and DeepSeek
filled them anyway; that run is not evidence and is not archived. The run
above had every file.

Before any tenforty run, every figure was derived again by hand from the forms
(scratch arithmetic in exact decimals, half-up rounding). The hand figures,
DeepSeek and GLM agree on all 378 figures; there was no disagreement to settle.

## Sources (retrieved 2026-12-18)

| Document | URL | SHA-256 |
|---|---|---|
| Form IT-40 2024 | https://forms.in.gov/Download.aspx?id=16344 | 40a74cf94b0e1152ca58dcf0594365d225c3b4123e51ee7df433b12a680f9d4d |
| Form IT-40 2025 | https://forms.in.gov/Download.aspx?id=16914 | 0b5d74cffea1dc758eff500a8d74bf020b53b977b57e04b12ce344316234b785 |
| IT-40 booklet 2024 | https://forms.in.gov/Download.aspx?id=16379 | baeb0f32c6838b49760c1330ed89abbe16033af1be6aedb14e83e0fd35395f6d |
| IT-40 booklet 2025 | https://forms.in.gov/Download.aspx?id=16915 | b571f21423925108109187c58d0c9ec106bc4d1051d517e563a940228ed0c79c |
| Schedule 1 2024 | https://forms.in.gov/Download.aspx?id=16352 | fb73a59fc71b825303ae096d2f021f8a9a79d886d6407aae1c95ac65cf02f516 |
| Schedule 1 2025 | https://forms.in.gov/Download.aspx?id=16932 | 5d870d022418a23e3e40e6980a60f5588586f2f4853e59791b96ce03732f4594 |
| Schedule 2 2024 | https://forms.in.gov/Download.aspx?id=16353 | e1ddef401314fa0e886128b98ce882036e9c9af1aab51488d75686aebd4e3478 |
| Schedule 2 2025 | https://forms.in.gov/Download.aspx?id=16933 | 1e29c4f83b863296022ef0e2a2884cc6959223aeff8862bce5a4d554241f045a |
| Schedule 3 2024 | https://forms.in.gov/Download.aspx?id=16354 | c1de3b197877bdd94b78436b40b19606173132a0c7e25d4ddfaeacbc937804cb |
| Schedule 3 2025 | https://forms.in.gov/Download.aspx?id=16936 | 65f15ef124f06fb0fbe9d784cd17e5a94508bc0699b8ee6b35aa8fcb10e4e7fe |
| Schedule CT-40 2024 | https://forms.in.gov/Download.aspx?id=16337 | 5398bd554dd786d64395e9365f8dda599002392f2edb03e9ff443dddcd6f82a0 |
| Schedule CT-40 2025 | https://forms.in.gov/Download.aspx?id=16902 | 06a3ba4746ea8d966271d42492f87f2193bfa514ed9ba5b7e5801638d2c830b2 |

## Rules

- IT-40 line 8 (form): line 7 times 3.05% (2024) or 3% (2025). Line 9: county
  tax from Schedule CT-40.
- Schedule CT-40 lines 1-3 (form; booklet printed pp. 52-53): line 1A is IT-40
  line 7 when both spouses lived in the same county on January 1; line 2A is
  the rate for that county from the chart on the back of the schedule; line 3A
  is line 1A times line 2A. Lines 5-6 apply only to Perry County residents who
  worked in three Kentucky counties.
- County rate chart rows used (published table rows, CT-40 back page):

  | County (code) | 2024 | 2025 |
  |---|---|---|
  | Allen (02) | .0159 | .0159 |
  | Decatur (16) | .024875 | .0245 |
  | Fayette (21) | .026325 | .0282 |
  | Hamilton (29) | .011 | .011 |
  | Lake (45) | .015 | .015 |
  | Marion (49) | .0202 | .0202 |
  | Monroe (53) | .02035 | .0214 |
  | Porter (64) | .005 | .005 |
  | Randolph (68) | .03 | .03 |

- Schedule 1 line 3 (booklet p. 13): interest on obligations of other states
  acquired after December 31, 2011 is added back; Indiana obligations are not.
- Schedule 2 (form, both years): line 1, the lesser of $3,000 ($1,500 married
  filing separately) or rent paid; line 2, the lesser of $2,500 ($1,250) or
  Indiana property tax paid; line 3, the state tax refund on federal Schedule 1
  line 1; line 5, taxable Social Security (Form 1040 line 6b).
- Schedule 3 line 1: $2,000 married filing jointly, otherwise $1,000; line 2,
  $1,000 per dependent; line 3, $1,500 per qualifying child.
- Rounding: every entry to whole dollars, 50 cents up (booklet "Rounding
  Required").

## Figures

| Case | Year | Line 7 | Line 8 | Line 9 (CT-40 line 7) | Lines 8 + 9 |
|---|---|---|---|---|---|
| C1 Single, Marion | 2024 | 59,000 | 1,800 | 1,192 | 2,992 |
| C1 | 2025 | 59,000 | 1,770 | 1,192 | 2,962 |
| C2 MFJ, Porter | 2024 | 98,000 | 2,989 | 490 | 3,479 |
| C2 | 2025 | 98,000 | 2,940 | 490 | 3,430 |
| C3 Single, Randolph, rent $4,800 | 2024 | 41,000 | 1,251 | 1,230 | 2,481 |
| C3 | 2025 | 41,000 | 1,230 | 1,230 | 2,460 |
| C4 MFS, Hamilton, rent $2,000 | 2024 | 47,500 | 1,449 | 523 | 1,972 |
| C4 | 2025 | 47,500 | 1,425 | 523 | 1,948 |
| C5 MFJ, Allen, property tax $3,100 | 2024 | 75,500 | 2,303 | 1,200 | 3,503 |
| C5 | 2025 | 75,500 | 2,265 | 1,200 | 3,465 |
| C6 MFS, Lake, property tax $900 | 2024 | 38,100 | 1,162 | 572 | 1,734 |
| C6 | 2025 | 38,100 | 1,143 | 572 | 1,715 |
| C7 Single, Monroe, refund $1,500 and Social Security $8,000 | 2024 | 39,000 | 1,190 | 794 | 1,984 |
| C7 | 2025 | 39,000 | 1,170 | 835 | 2,005 |
| C8 Single, Decatur, OOS bond interest $1,000 | 2024 | 50,000 | 1,525 | 1,244 | 2,769 |
| C8 | 2025 | 50,000 | 1,500 | 1,225 | 2,725 |
| C9 HoH, one child, Fayette, rent $7,200 | 2024 | 48,500 | 1,479 | 1,277 | 2,756 |
| C9 | 2025 | 48,500 | 1,455 | 1,368 | 2,823 |

Half-dollar cases the rounding rule settles: C1 2024 line 8, 59,000 x .0305 =
1,799.50, 1,800; C3 2024 line 8, 1,250.50, 1,251; C4 line 9, 47,500 x .011 =
522.50, 523; C6 line 9, 571.50, 572.

## How the tests map the scenarios

`tests/in_it40_test.py` pins lines 7, 8, 9 and `state_total_tax` (lines 8 + 9)
for every case-year. The scenario inputs map as: wages to `w2_income`; county
to `state_facts.IN(county_code=...)` by the chart's code; rent to `rent_paid`;
property tax to `property_tax_paid`; C7's refund and Social Security, $9,500 in
federal AGI, to `schedule_1_income=9500` with `taxable_other_income=0`; C8 to
`tax_exempt_interest=3000` with `taxable_exempt_interest=1000`; C9's child to
`num_dependents=1, additional_exemption_children=1`.
