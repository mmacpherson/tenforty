# Blind derivation: VA individual income tax, tax years 2024 and 2025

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

# Virginia Form 760 scenarios (full-year residents)

Common facts for every scenario unless the scenario says otherwise: full-year
Virginia residents; the only income is W-2 wages; federal adjusted gross income
equals total wages; no Schedule ADJ additions, subtractions or deductions; no
Social Security or railroad benefits; no state income tax refund; nobody is
blind; nobody can be claimed as a dependent on another person's return; no
disability income subtraction; no Credit for Low-Income Individuals and no
Virginia Earned Income Credit is claimed; the federal return took the federal
standard deduction unless the scenario says it itemized. Use the Tax Rate
Schedule (not the tax table) wherever a tax amount is needed, and apply the
booklet's whole-dollar rounding rule to every amount entered.

For each scenario report these Form 760 lines as numbers: L1, L4 (total age
deduction), L9, L10, L11, L12, L15, L16, SPOUSE_VAGI (the spouse VAGI entered in
the Line 17 box; 0 if not filing status 2), L17, L18.

## S1 (2024)
Filing status Single. Born March 3, 1955. Wages $55,000.

## S2 (2024)
Filing status Single. Born June 10, 1938. Wages $90,000.

## S3 (2025)
Married filing jointly (federal and Virginia). Neither spouse is 65 or older
(both born in 1980). Taxpayer wages $60,000, spouse wages $10,000. No dependents.

## S4 (2025)
Married filing jointly. Taxpayer born April 2, 1958; spouse born July 9, 1975.
Taxpayer wages $50,000, spouse wages $30,000. No dependents.

## S5 (2024)
Married filing jointly. Taxpayer born February 1, 1956; spouse born
September 20, 1957. Taxpayer wages $50,000, spouse wages $30,000. No dependents.

## S6 (2025)
Federal head of household, born 1985, wages $40,000, two dependent children
claimed on the federal return.

## S7 (2024)
Filing status Single, born 1980, wages $120,000. The federal return itemized
deductions. The completed Virginia Schedule A line 19 is $15,000.

## S8 (2024)
Filing status Single, born 1980, wages $120,000. The federal return itemized
deductions. The completed Virginia Schedule A line 19 is $7,000.

## S9 (2025)
Married filing jointly, both born in 1980. Taxpayer wages $40,001, spouse wages
$8,000. One dependent child.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "VA", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
