# Blind derivation: OR individual income tax, tax years 2024 and 2025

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

# Blind derivation: OR Form OR-40, tax years 2024 and 2025

Full-year Oregon residents, not residents of any other state. Nobody can be claimed as a dependent by
someone else. Nobody is blind or has a severe disability, and no dependent has a qualifying disability. No
Oregon additions, subtractions or credits other than those the facts below call for. "65+" means the person
turned 65 by January 1 of the year after the tax year; everyone else is younger. Wages are W-2 box 1 wages.

The federal return is stipulated: take federal adjusted gross income (Form 1040 line 11) and federal tax after
nonrefundable credits (Form 1040 line 22) as given. There is no excess advance premium tax credit, no
Schedule 2 line 8, 16 or 17 tax, no American Opportunity credit, no refundable adoption credit and no
premium tax credit.

- R1: Single, under 65, no dependents. Federal AGI 70,000, made of wages 54,000, taxable Social Security
  benefits of 6,000 (Form 1040 line 6b) and a taxable refund of Oregon income tax of 4,000 (federal Schedule 1
  line 1). Form 1040 line 22 is 6,000. Standard deduction.
- R2: Single, under 65, no dependents. Wages 60,000; federal AGI 60,000. Interest exempt from federal income
  tax (Form 1040 line 2a) of 2,000: 1,500 from California municipal bonds and 500 from Oregon municipal
  bonds. Form 1040 line 22 is 5,000. Standard deduction.
- R3: Married filing jointly, both 65+, no dependents. Federal AGI 60,000 (pension income). Form 1040 line 22
  is 3,000. Standard deduction.
- R4 (2025 only): Single, under 65, no dependents. Wages 70,000 (including 6,000 of qualified tips and 2,000
  of qualified overtime premium); federal AGI 70,000. On federal Schedule 1-A the filer deducted 6,000 of
  qualified tips (line 13), 2,000 of qualified overtime compensation (line 21) and 1,000 of qualified
  passenger vehicle loan interest (line 30). Form 1040 line 22 is 6,500. Standard deduction for Oregon.
- R5: Single, under 65, no dependents. Wages 90,000; federal AGI 90,000. Form 1040 line 22 is 10,000. Paid in
  the year: home mortgage interest reported on Form 1098 of 9,000, real estate tax of 4,000, Oregon income tax
  withheld of 5,500, cash gifts to qualified charities of 1,500; no other deductible expenses. Claim whichever
  Oregon deduction is larger.
- R6: Head of household, 65+, one dependent (the filer's 10-year-old child). Federal AGI 40,000. Form 1040
  line 22 is 1,000. Standard deduction.

Report for both 2024 and 2025 (R4 for 2025 only), with exactly these keys and 0 where a line is zero or
blank: `line_7`, `line_8` (total additions), `line_10` (federal tax liability subtraction), `line_11`,
`line_12`, `line_13` (total Schedule OR-ASC subtractions), `line_15`, `line_16` (Oregon itemized deductions
from Schedule OR-A line 23, even if not used), `line_17` (standard deduction), `line_18`, `line_19`,
`line_20` (tax), `line_25` (exemption credit), `line_31`. Add no other keys.

In notes.md, quote for each year: the federal tax liability subtraction worksheet and Table 4 rows used; the
Schedule OR-ASC codes used and why each income item is or is not an addition or subtraction; the standard
deduction table and the age 65 addition; the Schedule OR-A lines used and the treatment of Oregon income tax;
the tax table row or rate chart used for line 20; the exemption credit worksheet; every rounding instruction.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "OR", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
