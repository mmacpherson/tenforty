# Oregon OR-40 no-surprises readings, 2024 and 2025

Evidence kind: **Independent derivation**. DeepSeek-V4.1-Flash-1017 and
GLM-5.3-Flash, separately, in sandboxes holding only the official documents
below and the scenarios, with no repository and no tenforty output
(`cold-derive`, run `cold-or-or-no-surprises-20261218T211406Z`, 2026-12-18).
Every figure was first derived by hand from the same documents, before
tenforty was run; the hand values equal DeepSeek's in all 154 cells. GLM
agrees on 138; its 16 other cells are settled below. Reviewer: Claude Opus
5.5.

The scenarios are in [task.md](or-no-surprises-2024-2025/task.md); both
submissions are archived beside it. GLM named its cases A-K in scenario and
year order (A = R1 2024, B = R1 2025, ..., G = R4 2025, ..., K = R6 2025), so
the tool's automatic comparison matched nothing; the comparison below is by
hand.

## Sources

| File | URL | SHA-256 |
|---|---|---|
| 2024 OR-40 instructions | https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2024.pdf | 697d45e372fa352d1f4edd5e3299dc8a6b81c1b1ee91ba6217c0025489d8b1b7 |
| 2025 OR-40 instructions (Rev. 01-29-26) | https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2025.pdf | 4ee45bad719499e2b69977b0db15de75ed063ac631b151fdefe3db081fa1eaeb |
| 2024 Form OR-40 | https://www.oregon.gov/dor/forms/FormsPubs/form-or-40_101-040_2024.pdf | 28210d1a2aa30f436071d941b16bd0eb338380e4916e96c23fc82c605983ff75 |
| 2025 Form OR-40 | https://www.oregon.gov/dor/forms/FormsPubs/form-or-40_101-040_2025.pdf | eaa5ca450083c7717e46846ce69d1b71ea64bcc58ae48d7f9c25ed9c8e9a56e6 |
| 2024 Publication OR-17 | https://www.oregon.gov/dor/forms/FormsPubs/publication-or-17_101-431_2024.pdf | 9b52cfb6979a4345470591bf8480d44ec1b1e2793990759d6ccf4006d53d9cba |
| 2025 Publication OR-17 | https://www.oregon.gov/dor/forms/FormsPubs/publication-or-17_101-431_2025.pdf | 3ccfb6b46d9e221cefa0f3f867d0799bb53192005486b90446d9205f2b9cc7f6 |
| 2024 Schedule OR-A | https://www.oregon.gov/dor/forms/FormsPubs/schedule-or-a_101-007_2024.pdf | ab606a14c6fd89cc113f763665fe6588cfe3d0171f3a783748114f05852a6ce2 |
| 2025 Schedule OR-A | https://www.oregon.gov/dor/forms/FormsPubs/schedule-or-a_101-007_2025.pdf | f4a342d9dc71178ad4094cca71ab7753c431d1e512a1f10602ca378254d4f204 |

Retrieved 2026-12-18. The Portland-area thresholds and rates on
docs/states/OR.md come from the City of Portland Revenue Division page
https://www.portland.gov/revenue/personal-tax (read 2026-12-18), not from this
derivation.

## Rules used (hand derivation)

- Whole dollars, 50 cents up: instructions p. 14, "Don't enter cents".
- Line 10: worksheet line 1 is Form 1040 line 22; the cap is Table 4, $8,250
  (2024) or $8,500 (2025) below $125,000 single federal AGI.
- Lines 11 and 12: Social Security on Form 1040 line 6b; the Oregon refund on
  Schedule 1 line 1, "Don't include local, county, or other states' tax
  refunds."
- Line 8: Publication OR-17, addition code 158, interest on bonds of another
  state; Oregon bonds stay exempt.
- Line 13 (2025): Publication OR-17, subtraction codes 390, 391 and 392:
  "Oregon allows the same deduction ... that is allowed on your federal
  return. Full-year residents. Enter the amount you're claiming on your
  federal return on Schedule OR-ASC, Section B."
- Line 17: Table 5 ($2,745 / $5,495 / $4,420 for 2024, $2,835 / $5,670 /
  $4,560 for 2025) plus, per box checked, "$1,200 if single or head of
  household filing status; or $1,000 for all other filers."
- Line 16: Schedule OR-A line 5 "Don't include Oregon income tax"; line 9
  limit $10,000 (2024) or $40,000 (2025); line 23 adds lines 4, 11, 17, 21
  and 22.
- Line 20: tax table rows below $50,000 (column S single, column J joint and
  head of household): 2024 49,500-49,600 J $3,734; 33,300-33,400 J $2,317;
  2025 49,300-49,400 J $3,699; 33,200-33,300 J $2,290. Charts at or above
  $50,000: $4,073 (2024) or $4,065 (2025) plus 8.75% of the excess over
  $50,000 (chart S).
- Line 25: exemption credit worksheet, $249 (2024) or $256 (2025) per
  exemption at federal AGI $100,000 or less (single) or $200,000 or less.

## Figures adopted

| Case | Year | L7 | L8 | L10 | L11 | L12 | L13 | L15 | L16 | L17 | L18 | L19 | L20 | L25 | L31 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| R1 | 2024 | 70000 | 0 | 6000 | 6000 | 4000 | 0 | 54000 | 0 | 2745 | 2745 | 51255 | 4183 | 249 | 3934 |
| R1 | 2025 | 70000 | 0 | 6000 | 6000 | 4000 | 0 | 54000 | 0 | 2835 | 2835 | 51165 | 4167 | 256 | 3911 |
| R2 | 2024 | 60000 | 1500 | 5000 | 0 | 0 | 0 | 56500 | 0 | 2745 | 2745 | 53755 | 4402 | 249 | 4153 |
| R2 | 2025 | 60000 | 1500 | 5000 | 0 | 0 | 0 | 56500 | 0 | 2835 | 2835 | 53665 | 4386 | 256 | 4130 |
| R3 | 2024 | 60000 | 0 | 3000 | 0 | 0 | 0 | 57000 | 0 | 7495 | 7495 | 49505 | 3734 | 498 | 3236 |
| R3 | 2025 | 60000 | 0 | 3000 | 0 | 0 | 0 | 57000 | 0 | 7670 | 7670 | 49330 | 3699 | 512 | 3187 |
| R4 | 2025 | 70000 | 0 | 6500 | 0 | 0 | 9000 | 54500 | 0 | 2835 | 2835 | 51665 | 4211 | 256 | 3955 |
| R5 | 2024 | 90000 | 0 | 8250 | 0 | 0 | 0 | 81750 | 14500 | 2745 | 14500 | 67250 | 5582 | 249 | 5333 |
| R5 | 2025 | 90000 | 0 | 8500 | 0 | 0 | 0 | 81500 | 14500 | 2835 | 14500 | 67000 | 5553 | 256 | 5297 |
| R6 | 2024 | 40000 | 0 | 1000 | 0 | 0 | 0 | 39000 | 0 | 5620 | 5620 | 33380 | 2317 | 498 | 1819 |
| R6 | 2025 | 40000 | 0 | 1000 | 0 | 0 | 0 | 39000 | 0 | 5760 | 5760 | 33240 | 2290 | 512 | 1778 |

R5 2025 line 20 is $4,065 + 8.75% x $17,000 = $5,552.50, which rounds up to
$5,553 (p. 14).

## Disagreements and how each was settled

- **R1 lines 15, 19, 20, 31, both years (GLM).** GLM wrote "Line 14 = 6000 +
  4000 = 10000", leaving out its own line 10 of 6,000. The form's line 14 is
  "Add lines 10 through 13", 16,000, so line 15 is 54,000. DeepSeek and the
  hand derivation agree.
- **R2 2025 lines 15, 19, 20, 31 (GLM).** GLM wrote "Line 15 = 61500 - 5000 =
  66500", an arithmetic slip; its own 2024 case has 56,500.
- **R3 2025 lines 25 and 31 (GLM).** GLM used $249, the 2024 amount; the 2025
  form's line 25 reads "multiply your total exemptions on line 6e by $256".
- **R5 line 17, both years (GLM).** GLM entered 0 for the standard deduction
  because the return itemizes; the scenario asked for line 16 even if unused
  but did not say so for line 17. Line 18 and every later figure agree; the
  test does not check line 17 for R5.

## Scenario notes

R1 lists wages of 54,000 with 6,000 of Social Security and a 4,000 refund but
stipulates federal AGI 70,000; DeepSeek flagged the 6,000 difference. Every
derivation used the stipulated AGI, as the scenario says to, and the test
stipulates the same AGI with 10,000 of `schedule_1_income` (wages 60,000), so
the Oregon figures are unaffected. DeepSeek also noted that R3's pension is
not identified as a federal pension (no code 307 subtraction) and that R2's
Oregon bond interest is outside federal AGI (no code 317 subtraction); both
match the scenarios' intent.

These figures are pinned in `tests/or_no_surprises_test.py`
(`test_derived_or_40_lines`), with federal AGI, Form 1040 line 22 and the
Schedule 1-A lines stipulated on a component graph.
