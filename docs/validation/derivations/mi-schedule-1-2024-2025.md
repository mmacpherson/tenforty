# Michigan MI-1040 Schedule 1 lines 1, 2, 14 and 16, 2024 and 2025

Evidence kind: **Independent derivation**. Derived 2026-12-18 from the
official documents listed below only, with no tenforty code or output. Two
models worked separately: DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash
(cold-derive run `cold-mi-mi-nosurprise-20261218T183740Z`). Before that run,
and before running tenforty, the agent that wrote the tests (Claude Opus 5.5)
derived every figure by hand from the same documents.

- All eight case-years agree: both model derivations and the hand derivation
  give the same figure on every line reported below. The tool's own summary
  reported no matches only because the two models labelled cases differently
  (`M1` and `M1-2024`); the figures were compared case by case.
- No disagreement needed settling.

Sources (SHA-256 of the files used; the same files as the
[2024-2025 fixture record](mi-2024-2025.md)):

| Document | URL | SHA-256 |
|---|---|---|
| 2024 MI-1040 | https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040.pdf | `5ba97732fad0ed55ecf4dee799ff8d5f894b6823f59e2b90d9298a6e13db345c` |
| 2024 book | https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040-Instructions.pdf | `70649c626de2e57ccc2ead002b8bbc5dab9c03c39fcb0fb88eda8d784ef1602a` |
| 2024 Schedule 1 | https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/Schedule-1.pdf | `f8cb0d13abafcf9083fce8a32dcfbb53ca1e0904f919a0f195e49f01cd4d1a82` |
| 2025 MI-1040 | https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2025/MI-1040.pdf | `98e6d52b88e412a5d51529bc3144bd137eb24554e30c918f63fdcf82cf9cd01c` |
| 2025 book | https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2025/MI-1040-Book.pdf | `35b38086176f867d1365e20f4f31a40b9b85ef68befb3e44d6021eb4502f66cd` |
| 2025 Schedule 1 | https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2025/Schedule-1.pdf | `6f3879625d686cd56feb20068a587cd13be0914cffca01a9ad8bada81850cc8c` |

Common facts for every scenario:

- Full-year residents, under 62, with no special exemption, no city income
  tax, no use tax and no credits.
- No other Schedule 1 line than the one each scenario names.
- Federal AGI is given in the scenario.

M1's federal amounts were computed by hand from IRS Schedule SE:
$60,000 × 0.9235 = $55,410, times 15.3% gives $8,477.73 of SE tax, and half of
that is $4,238.87.

| Case | Facts | tenforty inputs | Year | Sch. 1 line 9 | Sch. 1 line 31 | Line 14 | Line 16 | Line 17 |
|---|---|---|---|---:|---:|---:|---:|---:|
| M1 | Single, Schedule C profit 60,000; federal half-SE-tax deduction 4,238.87; AGI 55,761.13 | `self_employment_income=60000` | 2024 | 4,239 | 0 | 60,000 | 54,400 | 2,312 |
| M1 | | | 2025 | 4,239 | 0 | 60,000 | 54,200 | 2,304 |
| M2 | Single, wages 50,000; tax-exempt interest 2,000, all Ohio bonds | `tax_exempt_interest=2000`, `taxable_exempt_interest=2000` | 2024 | 2,000 | 0 | 52,000 | 46,400 | 1,972 |
| M2 | | | 2025 | 2,000 | 0 | 52,000 | 46,200 | 1,964 |
| M3 | Single, wages 30,000; unemployment 5,000; Michigan income tax refund 1,000 in AGI | `schedule_1_income=6000`, `taxable_other_income=5000` | 2024 | 0 | 1,000 | 35,000 | 29,400 | 1,250 |
| M3 | | | 2025 | 0 | 1,000 | 35,000 | 29,200 | 1,241 |
| M4 | Joint, both 60, wages 60,000; taxable Social Security disability 8,000 | `schedule_1_income=8000`, `taxable_other_income=0` | 2024 | 0 | 8,000 | 60,000 | 48,800 | 2,074 |
| M4 | | | 2025 | 0 | 8,000 | 60,000 | 48,400 | 2,057 |

Arithmetic:

- M1: line 10 = 55,761.13 rounded to 55,761, and line 11 = 4,238.87 rounded
  to 4,239, so line 12 = 60,000.
- Line 17 is 4.25% of line 16, rounded half up (book p. 5): M1 2025
  2,303.50 → 2,304; M2 2025 1,963.50 → 1,964; M3 2024 1,249.50 → 1,250.
- Exemptions are $5,600 (2024) and $5,800 (2025) per person.

The `taxable_other_income` input is how tenforty expresses these rules:

- M3: the refund is subtracted on Schedule 1 line 16; unemployment is not
  subtracted (book, line 23: "Miscellaneous subtractions do not include ...
  Unemployment benefits included in AGI").
- M4: the taxable Social Security is subtracted on Schedule 1 line 14.

Rules quoted by the derivations:

- Schedule 1 line 1: "Gross interest and dividends from obligations issued by
  states (other than Michigan) or their political subdivisions."
- Schedule 1 line 2: "Deduction for taxes on or measured by income, including
  self-employment tax, taken on your federal return". Book p. 13, both years:
  "Michigan residents enter the deduction taken for self-employment tax on
  your federal return".
- Schedule 1 line 14: "Taxable Social Security benefits or military pay (not
  retirement/pension) included on MI-1040, line 10".
- Schedule 1 line 16: "Michigan state and local income tax refunds received
  in [year] and included on MI-1040, line 10".

Pinned by `tests/mi_1040_test.py::test_schedule_1_lines_match_the_derivation`.
