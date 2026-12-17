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
and Yonkers, Form IT-201; nobody can be claimed as someone else's dependent; nobody is 59 1/2
or older and nobody has pension, annuity, Social Security or U.S. government bond interest; no
credits other than the New York State household credit (line 40); no line 45 other taxes; the
standard deduction (nobody itemizes). Federal AGI is W-2 box 1 wages only: federally
tax-exempt interest (federal Form 1040 line 2a) is not in federal AGI. "Dependents" are
dependents listed in item H. New York additions and subtractions (lines 20-31) are 0 except
as a scenario's facts require.

Where a scenario gives tax-exempt interest, it is interest on municipal bonds, split by the
state that issued the bonds as stated. Where a scenario gives section 414(h) contributions,
the filer is a New York State public employee whose W-2 box 14 shows those 414(h) retirement
contributions; they are not included in W-2 box 1 wages.

| # | Year | Status | W-2 box 1 wages | Other |
|---|---|---|---:|---|
| F1 | 2025 | Single | 80,000 | Tax-exempt interest 10,000, all from bonds of the State of Ohio |
| F2 | 2024 | Single | 40,000 | Tax-exempt interest 3,000: 1,200 from bonds of a New Jersey city, 1,800 from bonds of the State of New York |
| F3 | 2025 | Married filing jointly | 50,000 | Tax-exempt interest 2,000, all from bonds of the State of California |
| F4 | 2024 | Married filing jointly | 150,000 | Tax-exempt interest 5,000: 2,000 from bonds of the State of Texas, 3,000 from bonds of a New York county |
| F5 | 2025 | Single | 60,000 | Section 414(h) contributions 3,000 |
| F6 | 2024 | Head of household | 120,000 | One dependent; section 414(h) contributions 4,000 |
| F7 | 2025 | Single | 100,000 | Section 414(h) contributions 5,000; tax-exempt interest 6,000: 4,000 from bonds of the State of Illinois, 2,000 from bonds of New York City |
| F8 | 2024 | Married filing jointly | 90,000 | Section 414(h) contributions 2,500; tax-exempt interest 1,500, all from bonds of the State of New York |

Report exactly these keys for every scenario, as numbers, writing 0 where a line is zero or blank:
`federal_agi`, `line_19`, `line_20`, `line_21`, `line_24`, `line_33`, `line_34`, `line_35`,
`line_36`, `line_37`, `line_38`, `line_39`, `line_40`, `line_46`. If a tax computation
worksheet applies, add one key per worksheet line, `worksheet_line_1`, `worksheet_line_2` and so
on, using the worksheet's own line numbers. In `arithmetic`, name the line 39 method (tax table
row, rate schedule, or worksheet number) and say why the instructions require that one; for a
table row, quote the row's bounds and the amount printed for the status. In `citations`, quote the
instruction that decides what goes on lines 20 and 21. In notes.md, quote any instruction on
rounding worksheet lines or the line 39 result, with its page; if there is none, say so and give
line 39 both ways in `alternates` wherever it matters. Each scenario has one tax year, given in its
row; report only that year.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "NY", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
