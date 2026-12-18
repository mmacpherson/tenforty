# Blind derivation: OH individual income tax, tax years 2024 and 2025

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

Full-year Ohio residents, not residents of any other state. Nobody can be claimed as a dependent by someone
else. No school district tax, no Ohio additions or deductions and no credits other than those the facts
below call for. Nobody has claimed a lump sum retirement or lump sum distribution credit before. "65+" means
65 or older by December 31 of the tax year; everyone else is under 65. No federal adjustments to income.
Wages are W-2 box 1 wages. Where a joint return meets the tests for the joint filing credit, claim it. Where
a return has a federal earned income credit, compute it from the IRS earned income credit table in the Form
1040 instructions (filers with qualifying children have valid SSNs, the children meet every test, and
investment income is 0) and claim the Ohio earned income credit.

- N1: Single, under 65, no dependents. Wages 50,000. A taxable refund of state income tax of 2,000 (federal
  Schedule 1 line 1; the filer itemized last year). Taxable Social Security benefits of 9,000 (Form 1040 line 6b).
- N2: Single, under 65, no dependents. Wages 60,000. Interest of 3,000 on California municipal bonds and 1,500
  on Ohio municipal bonds, all exempt from federal income tax (Form 1040 line 2a 4,500).
- N3: Married filing jointly, both under 65, no dependents. Filer wages 42,000. Spouse received 7,000 of
  unemployment compensation (federal Schedule 1 line 7) and has no other income.
- N4: Head of household, under 65, one qualifying child who is also the filer's dependent. Wages 45,000.
- N5: Married filing jointly, both under 65, three qualifying children who are also their dependents. Filer
  wages 40,000; spouse wages 5,000.
- N6: Single, 65+, no dependents. Wages 10,000. Pension of 30,000 from a former employer's qualified plan,
  received on account of retirement (Form 1040 line 5b; Form 1099-R, not a total lump sum distribution).
- N7: Married filing jointly, both 65+, no dependents. Filer: pension of 50,000 from a former employer's
  qualified plan, received on account of retirement. Spouse: traditional IRA distribution of 6,000 received on
  account of retirement. Neither is a total lump sum distribution. Taxable Social Security benefits of 30,000
  (Form 1040 line 6b), half each. No other income.
- N8: Single, under 65, no dependents. Wages 25,000. Pension of 4,000 from a former employer's qualified plan
  received on account of retirement (not a lump sum).

Report for both 2024 and 2025, with exactly these keys and 0 where a line is zero or blank: `federal_agi`,
`federal_eic` (Form 1040 earned income credit), `line_2a`, `line_2b`, `ohio_agi` (IT 1040 line 3),
`exemption_amount` (line 4), `income_tax_base` (line 5), `line_7`, `line_8c`, `magi_less_exemptions`,
`credits_line_2` (retirement income credit), `credits_line_4` (senior citizen credit), `credits_line_9`
(exemption credit), `credits_line_11`, `credits_line_12` (joint filing credit), `credits_line_13` (earned
income credit), `line_9`, `line_10`. Add no other keys.

In notes.md, quote for each year: each Schedule of Adjustments line used and why each amount above is or is
not on it; the retirement income credit rule and table; the Ohio earned income credit rule and whether it is
refundable; the order of the Schedule of Credits lines and the base of the joint filing credit; the
qualifying-income rule for the joint filing credit; every rounding instruction.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "OH", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
