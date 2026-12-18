# California Form 540, 2024 and 2025: Schedule CA Part I line 27 columns B and C

Evidence kind: **Independent derivation.** Derived 2026-12-16 from official FTB
and IRS documents only, with no repository access and no tax software output.
Two open-weight models ran it cold on the same task and sources, GLM-5.3
(primary record) and DeepSeek v4.1 flash; they agree on every figure both
reported. The verbatim task, source index and both submissions are archived in
[`ca-2024-2025-schedule-ca-columns/`](ca-2024-2025-schedule-ca-columns/); the
repository's formatters normalize only trailing whitespace and final newlines.

The cases pin `state_facts.CA(income_subtractions=..., income_additions=...)`
(tenforty-s48h.84): the Schedule CA (540) Part I line 27 column B and column C
totals, and the transfer rule both years' instructions state for line 27: "If
column B is a negative number, transfer the amount as a positive number to Form
540, line 16" and "If column C is a negative number, transfer the amount as a
positive number to Form 540, line 14."

## Figures pinned

Copied exactly from `glm-5.3/submission.json`. `state_adjusted_gross_income` is
Form 540 line 17, `state_taxable_income` line 19 and `state_total_tax` line 64.

| Case | Year | Status | Wages | Col B | Col C | Other | Line 14 | Line 16 | Line 17 | Line 19 | Line 64 |
| --- | --- | --- | ---: | ---: | ---: | --- | ---: | ---: | ---: | ---: | ---: |
| A1 | 2025 | Single | 80,000 | 6,000 | 0 | | 6,000 | 0 | 74,000 | 68,294 | 2,695 |
| A2 | 2025 | Single | 80,000 | 0 | 9,000 | | 0 | 9,000 | 89,000 | 83,294 | 4,033 |
| A3 | 2024 | MFJ | 150,000 | 20,000 | 4,000 | one dependent | 20,000 | 4,000 | 134,000 | 122,920 | 3,995 |
| A4 | 2025 | Single | 252,202 | 0 | 100,000 | | 0 | 100,000 | 352,202 | 346,496 | 28,510 |
| A5 | 2025 | HoH | 60,000 | -2,500 | 0 | one dependent | 0 | 2,500 | 62,500 | 51,088 | 172 |
| A6 | 2024 | Single | 40,000 | 50,000 | 0 | | 50,000 | 0 | -10,000 | 0 | 0 |
| A7 | 2024 | Single | 90,000 | 0 | -3,000 | | 3,000 | 0 | 87,000 | 81,460 | 3,973 |

A4 keeps the exemption credit unreduced: the AGI Limitation Worksheet keys on
line 13 (federal AGI, one dollar under the threshold), not line 17. In A6 lines
15 and 17 are -10,000; one model noted that the form does not say how a
negative line 17 is shown, so the record carries it as the signed amount.
