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
someone else's dependent; nobody is blind; everyone is under 65; standard deduction on the
federal and California returns; no credits on lines 40-46; no line 61 AMT; no line 34 or
line 63 amounts. "Dependents" are qualifying dependents on the federal return, eligible for
the Form 540 line 10 dependent exemption credit. Unless a scenario says otherwise, W-2 box 16
state wages equal box 1 wages and there are no adjustments to income.

| # | Year | Status | W-2 box 1 wages | Other facts |
|---|---|---|---:|---|
| C1 | 2025 | Single | 80,000 | Unemployment compensation of 2,000 (federal Schedule 1 line 7). California State Lottery winnings of 3,000, reported federally on Schedule 1 line 8b. Interest of 1,500 on U.S. Treasury notes, included in federal taxable interest (Form 1040 line 2b). Federal line 2a tax-exempt interest of 1,000, all from State of Oregon bonds. A 5,000 rollover from a section 529 plan to a Roth IRA, excluded from federal income. |
| C2 | 2024 | Married/RDP filing jointly, two dependents | 140,000 | The employer contributed 4,000 to a health savings account through the cafeteria plan (W-2 box 12 code W, excluded from box 1); W-2 box 16 California wages are 144,000. A 900 California income tax refund for the prior year, taxable federally (Schedule 1 line 1). Interest of 2,000 on U.S. savings bonds, in federal taxable interest. |

Report for each scenario: federal AGI (Form 1040 line 11; 2025 line 11b), each Schedule CA (540)
Part I entry you make in column B and column C (by line), the line 27 column B and column C
totals, and Form 540 lines 13, 14, 15, 16, 17, 18, 19, 31 (Tax Table row or Rate Schedule, and
which), 32 (with the AGI Limitation Worksheet if it applies), 33, 35, 48, 62 and 64. Quote the
Schedule CA instruction used for each entry, and state every rounding choice.

Report exactly these keys for every scenario, writing 0 where a line is zero or blank:
`federal_agi`, `schedule_ca_line_27_column_b`, `schedule_ca_line_27_column_c`, `line_13`, `line_14`,
`line_15`, `line_16`, `line_17`, `line_18`, `line_19`, `line_31`, `line_32`, `line_33`, `line_35`,
`line_48`, `line_62`, `line_64`. Add no other keys. Each scenario has one tax year, given in its
row; report only that year.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "CA", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
