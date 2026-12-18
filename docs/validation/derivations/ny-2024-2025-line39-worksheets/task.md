# Blind derivation: NY individual income tax, tax years 2024 and 2025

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

Common facts for every scenario: full-year New York State residents outside New York City
and Yonkers; nobody can be claimed as someone else's dependent; no New York additions or
subtractions (lines 20-31 are 0) unless stated; no credits other than the New York State
household credit (line 40); no line 45 other taxes. Federal AGI is W-2 wages only.
"Dependents" are dependents listed in item H. Where an IT-196 line 49 amount is given,
take it as already correct.

Report for each scenario: federal AGI, IT-201 lines 19, 33, 34 (standard or itemized),
35, 36, 37, 38, 39 (which method: tax table row, rate schedule, or which tax computation
worksheet, with every worksheet line), 40, 43, 44 and 46. State every rounding choice,
including whether worksheet lines are rounded.

| # | Year | Status | Wages | Other |
|---|---|---|---:|---|
| N1 | 2025 | MFJ | 130,000 | two dependents |
| N2 | 2024 | MFJ | 130,000 | two dependents |
| N3 | 2025 | Single | 120,000 | |
| N4 | 2024 | Head of household | 140,000 | one dependent |
| N5 | 2025 | Single | 400,000 | |
| N6 | 2025 | MFJ | 360,000 | IT-196 line 49 of 30,000 |
| N7 | 2024 | Head of household | 300,000 | one dependent |
| N8 | 2025 | Single | 160,000 | |
| N9 | 2024 | Single | 90,000 | IT-196 line 49 of 20,000 |
| N10 | 2025 | MFJ | 100,000 | three dependents |
| N11 | 2024 | Qualifying surviving spouse | 115,000 | one dependent |
| N12 | 2025 | Single | 16,000 | |

Report exactly these keys for every scenario, as numbers, writing 0 where a line is zero or blank:
`federal_agi`, `line_19`, `line_33`, `line_34`, `line_35`, `line_36`, `line_37`, `line_38`, `line_39`,
`line_40`, `line_43`, `line_44`, `line_46`. If a tax computation worksheet applies, add one key per worksheet
line, `worksheet_line_1`, `worksheet_line_2` and so on, using the worksheet's own line numbers.
In `arithmetic`, name the line 39 method (tax table row, rate schedule, or worksheet number) and say why the
instructions require that one. In notes.md, quote any instruction on rounding worksheet lines or the line 39
result, with its page. If there is none, say so, and give line 39 both ways in `alternates` wherever it matters.
Each scenario has one tax year, given in its row; report only that year.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "NY", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
