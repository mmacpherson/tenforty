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
or older; no pensions, no tax-exempt interest, no U.S. government bond interest, no 414(h)
contributions; no credits other than the New York State household credit (line 40); no line 45
other taxes; the standard deduction (nobody itemizes on the New York return). "Dependents" are
dependents listed in item H. Federal AGI is W-2 wages plus the federal income items stated.

| # | Year | Status | W-2 wages | Other federal income |
|---|---|---|---:|---|
| H1 | 2025 | Single | 40,000 | Taxable Social Security benefits of 6,000 (federal Form 1040 line 6b) |
| H2 | 2024 | Married filing jointly | 120,000 | A refund of New York State income tax of 2,500, included in federal income on Schedule 1 line 1 because they itemized federally the year before; gambling winnings of 4,000 (Schedule 1 line 8b) |
| H3 | 2024 | Single | 18,500 | A refund of New York State income tax of 2,000, included in federal income on Schedule 1 line 1 |

Report exactly these keys for every scenario, as numbers, writing 0 where a line is zero or blank:
`federal_agi`, `line_19`, `line_24`, `line_25`, `line_27`, `line_31`, `line_32`, `line_33`,
`line_34`, `line_35`, `line_36`, `line_37`, `line_38`, `line_39`, `line_40`, `line_46`. If a tax
computation worksheet applies, add one key per worksheet line, `worksheet_line_1`,
`worksheet_line_2` and so on, using the worksheet's own line numbers. In `arithmetic`, name the line
39 method (tax table row, rate schedule, or worksheet number) and say why; for a table row, quote the
row's bounds and the amount printed for the status. Say which AGI the household credit table uses,
quoting the instruction. In `citations`, quote the instructions that decide lines 25 and 27. In
notes.md, quote any instruction on rounding worksheet lines or the line 39 result, with its page; if
there is none, say so and give line 39 both ways in `alternates` wherever it matters. Each scenario
has one tax year, given in its row; report only that year.


## Deliverables

1. /output/submission.json, valid JSON of this shape, numbers as numbers:

{"state": "NY", "cases": [{"id": "A", "year": 2024,
  "lines": {"line_7": 0, "line_8": 0}, "arithmetic": ["..."], "citations": ["..."],
  "alternates": [], "expressible": true}], "uncertainties": []}

Name each line key `line_` plus the form's own line number, or
`<schedule>_line_<n>` for a schedule, all lowercase. One entry per scenario per year.

2. /output/notes.md: the rules used, with quotations and citations.

Check that the JSON parses and covers every scenario and year, then stop.
