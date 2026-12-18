# Blind derivation: NC individual income tax, tax years 2024 and 2025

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

# North Carolina Form D-400 and Schedule S scenarios (full-year residents)

Common facts for every scenario unless the scenario says otherwise: full-year
North Carolina residents; federal adjusted gross income is exactly the sum of the
income items the scenario lists as included in federal adjusted gross income
(W-2 wages plus any item stated to be in federal AGI); tax-exempt interest is
NOT in federal adjusted gross income; nobody is 65 or older or blind; nobody can
be claimed as a dependent on another person's return; the federal return took
the federal standard deduction and the North Carolina return takes the N.C.
standard deduction; no Schedule S additions or deductions other than those the
scenario's facts require; no tax credits; no part-year or nonresident
allocation. Children listed are the filer's dependent children, U.S. citizens
with valid SSNs, who lived with the filer all year, and for each of them a
federal child tax credit was allowed. On a joint return all income is the
couple's together.

For each scenario and each year (2024 and 2025) report, as whole-dollar
numbers: Form D-400 lines L6, L7, L8, L9, L10a, L10b, L11, L12a, L12b, L14 and
L15; and Schedule S lines S1 (interest from obligations of states other than
NC), S16 (total additions), S17 (state or local income tax refund), S19
(taxable Social Security and railroad retirement) and S41 (total deductions).
Apply the instructions' rounding rule to every amount entered.

## X1 (2024 and 2025)
Single. Wages $60,000. Tax-exempt interest $5,000 not in federal AGI: $2,000
from Virginia general obligation bonds and $3,000 from North Carolina general
obligation bonds.

## X2 (2024 and 2025)
Married filing jointly. Wages $120,000. Two children, ages 8 and 12.
Tax-exempt interest $4,000 not in federal AGI, all from New York State bonds.

## O1 (2024 and 2025)
Single. Wages $60,000. Taxable Social Security benefits of $6,000 included in
federal AGI. A $1,000 prize from a radio contest included in federal AGI as
other income.

## O2 (2024 and 2025)
Married filing jointly. Wages $90,000. One child, age 8. A $1,500 Virginia
state income tax refund included in federal AGI (they itemized on the prior
year's federal return).

## O3 (2024 and 2025)
Head of household. Wages $40,000. One child, age 5. Unemployment compensation
of $3,000 included in federal AGI.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "NC", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
