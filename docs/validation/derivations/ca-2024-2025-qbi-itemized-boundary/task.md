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
someone else's dependent; nobody is blind; no credits on lines 40-46; no line 61 AMT
(check against Schedule P); no line 63 amounts; no California adjustments except as stated.
"Dependents" are qualifying dependents on the federal return, eligible for the Form 540
line 10 dependent exemption credit.

Report for each scenario: federal AGI (1040 line 11, 2025 line 11b), Form 540 lines 13,
14, 16, 17, 18, 19, 31 (state whether Tax Table row or Rate Schedule, and which row),
32 (with the AGI Limitation Worksheet lines if it applies), 33, 35, 48, 62 and 64.
State every rounding choice and every source line used.

| # | Year | Status | Inputs |
|---|---|---|---|
| Q1 | 2025 | Single | W-2 wages 60,000; Schedule C net profit 20,000 (non-SSTB, no W-2 wages paid, no UBIA); no other income |
| Q2 | 2024 | Single | Same as Q1 |
| I1 | 2024 | MFJ | W-2 wages 150,000; two dependents; California itemized deductions (Schedule CA (540) Part II line 30) of 40,000; the federal return itemizes |
| I2 | 2025 | MFJ | Same as I1 |
| I3 | 2025 | Single | W-2 wages 90,000; California itemized deductions (Schedule CA Part II line 30) of 3,000; federal return takes the standard deduction |
| I4 | 2025 | Head of household | W-2 wages 70,000; one dependent; California itemized deductions (Part II line 30) of 15,000; federal return takes the standard deduction |
| B1 | 2025 | MFJ | W-2 wages 111,412; both spouses 65 or older at year end; one dependent |
| B2 | 2025 | MFJ | W-2 wages 111,413; both spouses 65 or older; one dependent |
| B3 | 2024 | Single | W-2 wages 105,540; filer 65 or older; no dependents |
| B4 | 2024 | Single | W-2 wages 105,541; filer 65 or older; no dependents |


Key names: `federal_agi` for federal AGI, and `line_13`, `line_14`, ... for Form 540 lines. Each
scenario has one tax year, given in its row; report only that year.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "CA", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
