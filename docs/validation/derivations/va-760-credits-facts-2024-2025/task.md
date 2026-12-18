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

# Virginia Form 760 and Schedule ADJ scenarios (full-year residents)

Common facts for every scenario unless the scenario says otherwise: full-year
Virginia residents; the only income is W-2 wages; federal adjusted gross income
equals total wages; no Schedule ADJ additions, subtractions or deductions other
than those the scenario states; nobody is blind; nobody can be claimed as a
dependent on another person's return; nobody claims the National Guard, basic
military pay, or federal and state employee subtraction; no disability income
subtraction; no credit for tax paid to another state and no Schedule CR credit;
the federal return took the federal standard deduction. Dependents are the
filer's children, claimed on the federal return, and have no income of their
own. Nobody was born before 1960 unless the scenario gives a birth date. On a
joint return all wages are the taxpayer's; the spouse has no income, so the
spouse's VAGI is 0. Unless the scenario states a federal earned income credit,
none was claimed on the federal return (the filer was not eligible). Use the Tax
Rate Schedule (not the tax table) wherever a tax amount is needed, and apply the
booklet's whole-dollar rounding rule to every amount entered.

Where a scenario leaves a choice to the filer (the age deduction, or which
Schedule ADJ line 17 credit option to take), take the choice the instructions
direct ("Claim the credit that benefits you the most"); count a refundable
credit's benefit as its full amount and a nonrefundable credit's as the amount
by which it reduces the tax. Say which option you took and why.

For each scenario and its year report, as numbers: Form 760 lines L1, L2, L4,
L5, L6, L9, L12, L15, L16, L17, L18 and L23; Schedule ADJ lines 1 and 10 (family
VAGI), 11 (number of exemptions), the poverty guideline for that number
(`adj_poverty_guideline`), 12, 13, 14, 15 and 16a (2024; report 0 for 2025, where
they are reserved), 16b and 17; `adj_line_17_option` (1 nonrefundable, 2
refundable, 0 no credit); and `tax_after_nonrefundable_credit`: Form 760 line
18 less line 23 when the line 17 credit is the nonrefundable option, otherwise
line 18. Report 0 for Schedule ADJ lines 10-13 when the return is not eligible
for the Credit for Low-Income Individuals, and say why in the citations.

## Credit for Low-Income Individuals near the poverty guideline

G1-G9 are 2024 returns, G10-G18 are 2025 returns.

- G1: 2024, Single, wages $15,059
- G2: 2024, Single, wages $15,060
- G3: 2024, Single, wages $15,061
- G4: 2024, federal head of household, one dependent child, wages $20,439
- G5: 2024, federal head of household, one dependent child, wages $20,440
- G6: 2024, federal head of household, one dependent child, wages $20,441
- G7: 2024, married filing jointly, two dependent children, wages $31,199
- G8: 2024, married filing jointly, two dependent children, wages $31,200
- G9: 2024, married filing jointly, two dependent children, wages $31,201
- G10: 2025, Single, wages $15,649
- G11: 2025, Single, wages $15,650
- G12: 2025, Single, wages $15,651
- G13: 2025, federal head of household, one dependent child, wages $21,149
- G14: 2025, federal head of household, one dependent child, wages $21,150
- G15: 2025, federal head of household, one dependent child, wages $21,151
- G16: 2025, married filing jointly, two dependent children, wages $32,149
- G17: 2025, married filing jointly, two dependent children, wages $32,150
- G18: 2025, married filing jointly, two dependent children, wages $32,151

## R1 (2024 and 2025)
Single, wages $15,000.

## E1 (2024 and 2025)
Federal head of household, two dependent children, wages $40,000. Federal
earned income credit claimed on the federal return: $3,316 for 2024, $3,640
for 2025.

## E2 (2024 and 2025)
Federal head of household, two dependent children, wages $20,000. Federal
earned income credit claimed on the federal return: $6,960 for 2024, $7,152
for 2025.

## D1 (2024 and 2025)
Single, born March 3, 1955, wages $26,000.

## I2 (2024 and 2025)
Single, born March 3, 1955. Wages $50,000; taxable Social Security benefits
(federal Form 1040 line 6b) $10,000; a Virginia income tax refund of $1,000
reported as income on federal Schedule 1 line 1. Federal adjusted gross income
$61,000.

## I3 (2024 and 2025)
Single, wages $60,000. Tax-exempt interest (federal Form 1040 line 2a) $3,000:
$2,000 from Virginia municipal bonds and $1,000 from bonds of the State of
Ohio. Federal adjusted gross income $60,000.

## I4 (2024 and 2025)
Married filing separately (federal and Virginia, Filing Status 3). Taxpayer
born June 10, 1938, wages $40,000, no dependents. The spouse files a separate
return and is not 65 or older.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "VA", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
