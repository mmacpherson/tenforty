# California Form 540, 2024 and 2025: QBI, itemized and line 31 boundary cases

Evidence kind: **Independent derivation.** Derived 2026-12-16 from official FTB
and IRS documents only, with no repository access and no tax software output.
Two open-weight models ran it cold, each on the same task and sources: GLM-5.3
(primary record) and DeepSeek v4.1 flash (second derivation). The conductor
session ran them and adjudicated their one disagreement. The verbatim
task, source index and both submissions are archived beside this file in
[`ca-2024-2025-qbi-itemized-boundary/`](ca-2024-2025-qbi-itemized-boundary/);
the repository's formatters normalized only trailing whitespace and final newlines.
Every source is listed there by URL and SHA-256.

The scenarios cover three mechanisms no earlier CA record covers:

- Q1, Q2: wages plus Schedule C income. The federal QBI deduction is taken below
  AGI, so it never enters California AGI (tenforty-s48h.44).
- I1-I4: California itemized deductions, with and without federal itemizing.
- B1-B4: line 19 at $100,000 (the last Tax Table row) and $100,001 (the Tax
  Rate Schedules), with the line 9 senior credits.

## Figures pinned

Copied exactly from `glm-5.3/submission.json`. `state_taxable_income` is
Form 540 line 19 and `state_total_tax` is line 64.

| Case | Year | Status | Inputs | Line 19 | Line 31 | Line 32 | Line 64 | Derivations agreeing |
| --- | --- | --- | --- | ---: | ---: | ---: | ---: | --- |
| Q1 | 2025 | Single | wages 60,000; Schedule C 20,000 | 72,881 | 3,218 | 153 | 3,065 | one, plus adjudication |
| Q2 | 2024 | Single | same | 73,047 | 3,331 | 149 | 3,182 | one, plus adjudication |
| I1 | 2024 | MFJ | wages 150,000; 2 dependents; CA itemized 40,000 | 110,000 | 3,755 | 1,220 | 2,535 | two |
| I2 | 2025 | MFJ | same | 110,000 | 3,670 | 1,256 | 2,414 | two |
| I3 | 2025 | Single | wages 90,000; CA itemized 3,000 | 84,294 | 4,279 | 153 | 4,126 | two |
| I4 | 2025 | HoH | wages 70,000; 1 dependent; CA itemized 15,000 | 55,000 | 928 | 628 | 300 | two |
| B1 | 2025 | MFJ | wages 111,412; both 65+; 1 dependent | 100,000 | 3,068 | 1,087 | 1,981 | two |
| B2 | 2025 | MFJ | wages 111,413; both 65+; 1 dependent | 100,001 | 3,070 | 1,087 | 1,983 | two |
| B3 | 2024 | Single | wages 105,540; filer 65+ | 100,000 | 5,840 | 298 | 5,542 | two |
| B4 | 2024 | Single | wages 105,541; filer 65+ | 100,001 | 5,842 | 298 | 5,544 | two |

Lines 19, 31, 32 and 64 were reported by both models. Some other lines were
reported by only one of them (GLM: 15, 34, 47, 61, 63; DeepSeek: 7 to 11), so
those lines rest on a single derivation.

## Disagreement and resolution (Q1, Q2)

DeepSeek took federal AGI as 80,000. It said no Schedule SE was among its
sources, but both years' Schedule SE are in `INDEX.md`. GLM deducted half the
self-employment tax: 20,000 × 0.9235 = 18,470; 18,470 × 0.153 = 2,825.91;
half is 1,413 in whole dollars; AGI 78,587. The conductor checked GLM's
Schedule SE arithmetic against the forms and adopted it. Q1 and Q2 are
therefore **one derivation plus the conductor's adjudication**, not two
agreeing derivations.

## Scenario I3 wording

The request gave I3's 3,000 as "Schedule CA (540) Part II line 30". Line 30
cannot be 3,000: it is the larger of line 29 and the standard deduction. Both
models read the 3,000 as the amount before that comparison, which is line 29,
and entered the 5,706 standard deduction on Form 540 line 18.
`state_facts.CA(itemized_deductions=...)` takes the line 29 amount, and its
field description says so.

## Tax Table rows

The line 31 table rows the records cite were checked against the parsed FTB
tables in `tests/fixtures/ca_tax_table` before any comparison with the graph.
All six match: 2025 72,851-72,950 Single 3,218; 2024 72,951-73,050 Single 3,331;
2025 84,251-84,350 Single 4,279; 2025 54,951-55,050 HoH 928; 2025
99,951-100,000 MFJ 3,068; 2024 99,951-100,000 Single 5,840.
