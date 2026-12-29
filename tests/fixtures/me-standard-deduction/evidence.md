# Maine Form 1040ME standard deduction with age and blind boxes, 2024-2025

`cases.csv` is copied unchanged from an independent derivation made on
2026-12-24 (sources retrieved 2026-12-25 UTC). The deriving agent worked only
from Maine Revenue Services and IRS publications: it read no tenforty code, ran
no tenforty backend and saw no tenforty output. Nothing in the file was
produced or adjusted from tenforty. The conductor of the change reran the
derivation's verification (`derive.py sources . --verify`: `OK (verify)`, 73
hand checks, 308 rows, 1,001 and 1,000 parsed tax-table rows). The only change
is line endings: the derivation wrote CRLF, and the repository stores every
text file with LF (`.gitattributes`). Every byte between line endings is the
derivation's (source SHA-256, CRLF:
`cb447ac725c3656b20283808b234d1445c8af29860f2f5e0835f21003ac16e4d`; with LF:
`b729b47cb7dcb609a25e3801503f03cfb00471d8c8650c4017c1dfd1ab1aa1cf`).

308 rows, 154 per year. Each row is a full-year Maine resident with W-2 wages
only, the federal standard deduction, no Schedule 1A or 1S items, no
dependents and nobody who can be claimed as a dependent. Five filing statuses
(single, mfj, mfs, hoh, qss). Groups per year:

- **a** (15): wages of $40,000, $70,000 and $120,000, no boxes.
- **b** (54): the same wages with filer 65+, filer blind or both, for every
  status; on married filing jointly also spouse 65+, spouse blind and all four.
- **c** (40): the line 17 phase-out at threshold - 1, the threshold,
  threshold + range / 100 (worksheet line 5 exactly .0100) and threshold +
  range, each with no boxes and with the filer's blind box.
- **d** (40): the same four points of the line 18 exemption phase-out.
- **e** (5): wages of $12,000, where line 19 is negative.

Every worksheet line has its own column. `source_note` gives each row's
sources.

## Evidence kinds

- **Line 17** (`me_l17_std_before_phaseout`, `me_l17_deduction`): an
  **independent derivation**. 2024: the federal Form 1040 line 12 amount
  (1040ME instructions 2024 p.4, line 17 and worksheet line 6), which is the
  base amount plus $1,950 (single, head of household) or $1,550 (married,
  qualifying surviving spouse) per box checked for age 65 or blindness
  (federal chart, i1040gi 2024 p.34). 2025: Maine's own Standard Deduction
  Chart (1040ME instructions 2025 p.4): $15,000 single and separate, $30,000
  joint and surviving spouse, $22,500 head of household, plus $2,000 or
  $1,600 per box on lines 12a-12d. These are not the federal 2025 amounts,
  which the `fed_std_ded_1040_l12` column holds for comparison only. Then the
  phase-out worksheet (same page).
- **Line 18**: an **independent derivation**: line 13 x $5,000 (2024) or
  $5,150 (2025), then its phase-out worksheet (2024 p.4, 2025 p.5).
- **Line 20** (`me_l20_tax`): a **published table row** below $100,000
  (`table_row` names the interval; the full Maine Income Tax Table, whose
  $100 rows are priced at their midpoints), the **published rate schedule**
  rounded to whole dollars at and above $100,000, or 0 when line 19 is
  negative.
- **The whole return** (`me_l19_taxable_income`, `me_l24_net_tax`): an
  **independent derivation** from those lines; lines 20a, 21 and 23 are 0.

## Sources

| Source | URL | Last-Modified |
|---|---|---|
| 2024 Form 1040ME instructions | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_book_gen_instr.pdf> | 2025-01-17 |
| 2025 Form 1040ME instructions | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_gen_instr_w_cover_pg.pdf> | 2026-01-07 |
| 2024 Form 1040ME | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_Form%201040ME_ff.pdf> | 2025-01-17 |
| 2025 Form 1040ME | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040ME_fillable.pdf> | 2026-01-20 |
| 2024 Maine Income Tax Table | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_tax_tables_2.pdf> | 2025-01-27 |
| 2025 Maine Income Tax Table | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_tax_tables.pdf> | 2026-01-07 |
| 2024 tax rate schedules | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/ind_tax_rate_sched_2024.pdf> | 2023-11-13 |
| 2025 tax rate schedules | <https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/ind_tax_rate_sched_2025.pdf> | 2026-02-05 |
| 2024 Form 1040 instructions | <https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf> | 2025-01-07 |
| 2025 Form 1040 instructions | <https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf> | 2026-02-27 |

The derivation also read the estimated-tax phase-out worksheets and Schedule A
for each year, for corroboration only.

## Readings the derivation chose, with alternatives

- **Worksheet line 5** is printed as a four-place field; the derivation rounds
  it half up to four places. `me_l17_if_ratio_unrounded` gives line 17 with the
  unrounded ratio. It differs by $1 in 12 rows and never changes line 24.
- **Line 20** permits "the tax table or tax rate schedules". Below $100,000
  the derivation uses the table row; `tax_rate_schedule_unrounded` gives the
  schedule figure, up to about $4 away. At and above $100,000 it uses the
  schedule; `alt_tax_table_and_over_row` gives the table's "100,000 and over"
  row, $3 to $4 lower.
- `me_l17_if_age_boxes_only`, `me_l19_if_age_boxes_only` and
  `me_l24_if_age_boxes_only` give the figures with the blind boxes left out,
  for comparison only.

## Not settled by the sources

- A 2025 filer who can be claimed as a dependent: the chart has no limited
  amount (no such rows here).
- The 2025 booklet is contingent on Maine conformity legislation. The
  derivation left that open. The reviewer of the change (2026-12-25) reads
  it as settled: [36 M.R.S. §5124-C(1-B)](https://web.legislature.maine.gov/statutes/36/title36sec5124-C.html),
  as amended by P.L. 2025 c.650 Part K and c.752 §1, specifies the $15,000
  base, its multipliers and the federal additional deduction amounts, which
  is what the chart prints. tenforty did not download the statute; this is
  the reviewer's reading. Claimable (dependent) filers stay outside scope.
- Line 19 has no printed floor: the derivation reports it negative for the
  group e rows and the tax as 0.
- The 2025 standalone table prints one "0-100 -> 3" row where the booklet
  prints "0-50 -> 0" and "50-100 -> 3". No row lands there.

## Assumptions

Married filing separately: the spouse has income and files, so the filer has
one exemption and no spouse boxes. Qualifying surviving spouse has the
filer's boxes only. AGI equals wages.

## Tolerance

Every expected figure is whole dollars: the wages, chart amounts, exemption
amounts and table rows are printed in whole dollars, and the instructions (p.3)
round worksheet line 7 and schedule tax to whole dollars. Each figure is
compared within half a cent (`abs=0.005`), which admits binary floating point
and nothing a rounding rule could produce.
