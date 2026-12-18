# Blind derivation: MS individual income tax, tax years 2024 and 2025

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

Full-year Mississippi residents, not residents of any other state, filing Form 80-105. Nobody can be claimed
as a dependent by someone else. Everyone is under 65 and not blind unless stated. No dependents. No
adjustments to income (Form 80-105 lines 50 to 64 are 0), no credits, no use tax. "W-2 box 1" and
"W-2 box 16" are the federal and state wage boxes of the filer's only W-2, issued by a Mississippi employer.
Federal figures are as stated; do not recompute federal tax.

- M1: Single. W-2 box 1 and box 16 wages 50,000. Bank interest 1,000 (federal Schedule B). Interest exempt
  from federal tax (Form 1040 line 2a) of 5,000: 2,000 on Alabama municipal bonds and 3,000 on Mississippi
  municipal bonds.
- M2: Single, age 66. W-2 box 1 and box 16 wages 40,000. Social Security benefits of 20,000, of which 8,000
  is federally taxable (Form 1040 line 6b). A pension of 12,000 from the Public Employees' Retirement System
  of Mississippi, received on account of retirement after meeting the system's retirement-age and service
  requirements (federally taxable, Form 1040 line 5b). Unemployment compensation of 3,000 (Form 1099-G).
- M3: Single. W-2 box 1 wages 52,000; W-2 box 16 (state wages) 50,000. No other income.
- M4: Single. W-2 box 1 and box 16 wages 80,000. The filer itemizes on the federal return: state income tax
  3,500, real estate taxes 2,500, home mortgage interest 9,100, gifts to charity 2,000 (federal Schedule A
  total 17,100). No other deductible expenses.
- M5: Single. W-2 box 1 and box 16 wages 30,000. Non-Mississippi gambling winnings of 1,000 from a casino in
  Louisiana (federal Schedule 1 line 8b). Mississippi casino gambling winnings of 2,000 reported on Form W-2G
  (federal Schedule 1 line 8b), from which the casino withheld Mississippi tax.

Report for both 2024 and 2025, with exactly these keys and 0 where a line is zero or blank:
`line_38` (wages), `line_43` (interest income), `line_46` (taxable pensions and annuities), `line_47`
(unemployment compensation), `line_48` (other income), `line_49` (total income), `line_13` (Mississippi
adjusted gross income), `line_10`, `line_11`, `line_12`, `line_14` (standard or itemized deduction),
`line_15`, `line_16` (Mississippi taxable income), `line_17` (income tax due). Add no other keys.

In notes.md, quote for each year: the line 38 rule for which W-2 box to use; the line 43 rule on U.S.,
Mississippi and other states' obligations; the line 46 rule on Social Security and retirement income; the
rules for Mississippi and non-Mississippi gambling winnings; the itemized deduction rule on state income
taxes; the exemption and standard deduction amounts; the tax rate schedule and every rounding instruction.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "MS", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
