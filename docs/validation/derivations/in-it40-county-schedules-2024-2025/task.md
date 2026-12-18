# Blind derivation: IN individual income tax, tax years 2024 and 2025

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

# Indiana Form IT-40 scenarios: county tax, Schedule 1 and Schedule 2 (full-year residents)

Common facts for every scenario unless it says otherwise: full-year Indiana
residents for the whole tax year; the filer (and on a joint return, the spouse)
lived in the stated Indiana county on January 1 of the tax year and the spouse
lived in the same county; the only income is W-2 wages plus what the scenario
states; federal adjusted gross income (Form 1040 line 11) is the sum of the
amounts the scenario says are in it; everyone is under 65 and nobody is blind;
nobody can be claimed as a dependent on another return; no dependents unless the
scenario states them; no Schedule 1 add-backs or Schedule 2 deductions other than
those the scenario states; no credits of any kind; nobody worked in Kentucky. Apply
the booklet's whole-dollar rounding rule to every amount entered. Use the county
tax rate chart printed on the back of Schedule CT-40 for the tax year.

For each scenario and each year report, as numbers: Form IT-40 lines 1, 2, 3, 4,
5, 6, 7, 8 and 9; Schedule 1 line 3 (`sch1_line_3`) and line 7 (`sch1_line_7`);
Schedule 2 lines 1, 2, 3, 5 and 12 (`sch2_line_1`, `sch2_line_2`, `sch2_line_3`,
`sch2_line_5`, `sch2_line_12`); Schedule CT-40 line 1A, line 2A (the rate, as a
decimal), line 3A and line 7 (`ct40_line_1a`, `ct40_line_2a`, `ct40_line_3a`,
`ct40_line_7`); and `state_plus_county` = IT-40 line 8 plus line 9.

- C1: Single, wages $60,000, Marion County.
- C2: Married filing jointly, wages $100,000, Porter County.
- C3: Single, wages $45,000, Randolph County. Rent paid on the principal residence
  (an Indiana apartment subject to Indiana property tax, rented all year): $4,800.
- C4: Married filing separately (the spouse files a separate return and is not
  claimed), wages $50,000, Hamilton County. Rent paid on the principal residence
  (subject to Indiana property tax, rented all year): $2,000.
- C5: Married filing jointly, wages $80,000, Allen County. Indiana property tax
  paid on their principal residence, which they own and lived in all year:
  $3,100; none of it was deducted on federal Schedule C, E or F.
- C6: Married filing separately (the spouse files a separate return and is not
  claimed), wages $40,000, Lake County. Indiana property tax paid on the filer's
  principal residence, owned and lived in all year: $900; none deducted on
  federal Schedule C, E or F; the filer does not claim the Lake County
  residential income tax credit.
- C7: Single, wages $40,000, Monroe County. Federal AGI also includes a $1,500
  state income tax refund reported on federal Schedule 1 line 1 and $8,000 of
  taxable Social Security benefits (Form 1040 line 6b). Federal AGI is $49,500.
- C8: Single, wages $50,000, Decatur County. Federal Form 1040 line 2a
  (tax-exempt interest) is $3,000: $1,000 from Ohio municipal bonds bought in
  2018 and $2,000 from Indiana municipal bonds. Federal AGI is $50,000.
- C9: Head of household, wages $55,000, Fayette County. One dependent: the
  filer's 8-year-old son, who lived with the filer all year and has been claimed
  for the Indiana additional dependent child exemption in earlier years (not the
  first year). Rent paid on the principal residence (subject to Indiana property
  tax, rented all year): $7,200.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "IN", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
