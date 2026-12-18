# Blind derivation: CA individual income tax, tax years 2024 and 2025

You are an evidence researcher. Work only from the official documents in /sources
(/sources/INDEX.md lists each file's URL and SHA-256). Do not use tax software,
calculators, or figures you remember. `pdftotext -layout` is available; extract only
the pages you need.

For every scenario and every year asked for, derive the requested official form
lines. Show the arithmetic. Cite file, page, and line or table row for each amount
and rule, and quote the rule's words. Use the official tax table where the form
requires it, and quote the row. Round as the form instructs.

If the documents do not settle a point, say so: put the supported readings in
`alternates` and the gap in `uncertainties`. Never fill a gap from memory.

## Scenarios

Common facts for every scenario: full-year California residents; nobody can be claimed as
someone else's dependent; nobody is blind; everyone is under 65; no credits on lines 40-46;
no line 61 AMT (check against Schedule P); no line 63 amounts; standard deduction on both
returns unless stated. Federal AGI is W-2 wages only (no other federal income or
adjustments). "Dependents" are qualifying dependents on the federal return, eligible for
the Form 540 line 10 dependent exemption credit. The Schedule CA (540) Part I line 27
column B and column C totals are given directly; take them as already correct.

Report for each scenario: federal AGI, Form 540 lines 13, 14, 15, 16, 17, 18, 19, 31 (Tax
Table row or Rate Schedule, and which), 32 (with the AGI Limitation Worksheet if it
applies), 33, 35, 48, 62 and 64. Quote the rule used for any negative column total, and
state every rounding choice.

| # | Year | Status | Wages | Schedule CA Part I line 27 col B | col C | Other |
|---|---|---|---:|---:|---:|---|
| A1 | 2025 | Single | 80,000 | 6,000 | 0 | |
| A2 | 2025 | Single | 80,000 | 0 | 9,000 | |
| A3 | 2024 | MFJ | 150,000 | 20,000 | 4,000 | one dependent |
| A4 | 2025 | Single | 252,202 | 0 | 100,000 | |
| A5 | 2025 | Head of household | 60,000 | -2,500 | 0 | one dependent |
| A6 | 2024 | Single | 40,000 | 50,000 | 0 | |
| A7 | 2024 | Single | 90,000 | 0 | -3,000 | |

Report exactly these keys for every scenario, writing 0 where a line is zero or blank: `federal_agi`
(Form 1040 line 11; 2025 line 11b), `line_13`, `line_14`, `line_15`, `line_16`, `line_17`, `line_18`,
`line_19`, `line_31`, `line_32`, `line_33`, `line_35`, `line_48`, `line_62`, `line_64`. Add no other keys.
Each scenario has one tax year, given in its row; report only that year.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "CA", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
