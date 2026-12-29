# Schedule 8812 with Schedule R, and Massachusetts No Tax Status, 2024-2025

`cases.csv` is copied unchanged from an independent derivation made on
2026-12-25 (sources retrieved 2026-12-25 between 17:26 and 17:30 UTC). The
deriving agent worked only from the official IRS and Massachusetts DOR PDFs:
it read no tenforty code, ran no tenforty backend and saw no tenforty output.
It read the sibling Schedule R derivation (`tests/fixtures/schedule-r/`) only
for conventions. Its own check (`derive.py sources . --verify`) printed VERIFY
OK: 115 quoted strings found on their stated pages, 62 thresholds, rates and
amounts compared with the source text, the 2024 and 2025 federal Tax Tables
(0-100,000) and the Massachusetts 5.0% tables (9-24,000) checked contiguous,
and 981 hand values agreeing. Changing one hand value made it fail. The
coordinator reran the check (exit 0) and recomputed Schedule 8812 lines 13,
14 and 27, Schedule R line 22 against its limit and total tax for all 137
federal rows, and the No Tax Status decision, limited income credit and line
32 for all 60 Massachusetts rows, with no mismatch.

The only change is line endings: the derivation wrote CRLF, and the repository
stores every text file with LF (`.gitattributes`). Every byte between line
endings is the derivation's.

| File | Source SHA-256 (CRLF) | SHA-256 here (LF) |
|---|---|---|
| `cases.csv` | `1ae09a05780e3a9b09ba35b3baa8f0c14d0d8d118924ad7d67669b4ae67fea93` | `0da0a8302259ed00fd78e7f372598667f8a44570b729e0011f03d1df32d940c1` |

`form_8812_schedule_r_fixture_test.py` checks the LF digest.

## What the rows are

197 rows, every one an **independent derivation** (no published worked
example covers these households).

- **Part A, 137 federal rows** (2024: 72, 2025: 65). 65-or-older filers with
  qualifying children: Single (Schedule R box 1), married filing jointly with
  both 65 or older (box 3) or one (box 7), and head of household (box 1), with
  wages, a fully taxable pension and Social Security kept below the
  worksheet's base. Groups: the Schedule R credit stopped by tax 0, the Table 1
  limit, the start of tax, the child credit limited and in full, and the 2024
  Single window (AGI 16,555 to 17,499) where both credits share the tax.
  Columns: Form 1040 lines 1z-28, Schedule 1-A line 37, Schedule R lines 10-22
  and its Credit Limit Worksheet, Schedule 3 lines 6d and 8, Schedule 8812
  lines 4-27 and Credit Limit Worksheet A.
- **`supp_sch2_given`, 30 of the Part A rows**, carry a given Schedule 2
  line 3 amount (Form 1040 line 17), an input rather than a derived figure, so
  that line 18 is positive while taxable income is 0. Under the base facts the
  Schedule R credit is positive only for 2024 Single; these rows exercise the
  three limit situations (Schedule R limited by tax; Schedule R in full and the
  child credit limited; both in full) for every household and year. The test
  enters the amount as Schedule 2 line 2 (a graph input), which with no AMT
  makes line 3 exactly that amount; it asserts line 17.
- **Part B, 60 Massachusetts Form 1 rows** (30 per year): Single under 65,
  Single 65 or older and married filing jointly, around the No Tax Status
  threshold and the limited income credit, with wages, Social Security,
  pensions (Form 1 line 4), taxable IRA distributions (Schedule X line 2, so
  Form 1 line 9) and unemployment (line 8a), including mixed fractional-dollar
  pension and IRA rows.

## Sources

Instructions and forms for Schedules 8812, R, 2 and 3 and Form 1040 (2024,
2025), Schedule 1-A (2025), the Form 1040 instructions' Tax Tables and
standard deduction charts, from <https://www.irs.gov/pub/irs-prior/>; the
Massachusetts Form 1, its instructions and Schedule X (2024, 2025), from
<https://www.mass.gov/doc/>. Each row's `source_note` or `basis` names its
pages. Key rules:

- Schedule R's Credit Limit Worksheet subtracts Schedule 3 lines 1, 2 and 6l
  from Form 1040 line 18 (i1040sr 2024 p.5, 2025 p.4); Schedule 8812's Credit
  Limit Worksheet A subtracts Schedule 3 lines 1, 2, 3, 4, 5b, 6d, 6f, 6l and
  6m (i1040s8 2024 and 2025 p.4). So Schedule R comes first and the child
  credit takes what is left.
- Massachusetts: pensions on Form 1 line 4 at the federal taxable amount (2024
  p.9, 2025 p.10); IRA distributions "do not report the income here", but on
  Schedule X line 2 and so line 9 (2024 pp.9-10 and 19, 2025 pp.10-11 and 20);
  unemployment on line 8a; Social Security not reported. No Tax Status uses
  line 7 of the line 27 Massachusetts AGI worksheet (2024 p.12, 2025 p.13):
  Single $8,000, head of household $14,400 and joint $16,400, each plus $1,000
  per dependent. Every entry is in whole dollars, half up (2024 p.8, 2025 p.9).

## Assumptions the rows make

- Federal: citizens or residents all year with SSNs; nobody blind or a
  dependent; each child under 17 and a qualifying child; no other dependents;
  wages the only earned income; no earned income credit claimed; pensions
  fully taxable; 2025 senior deduction $6,000 per person 65 or older.
- Massachusetts: residents all year; no Schedule Y, B or D items, rent or
  other credits; the pension is a private-employer pension with no previously
  taxed contributions; the IRA amount is already the Massachusetts-taxable
  amount (Schedule X line 2 worksheet line 7); W-2 boxes 4 and 6 are 6.2% and
  1.45% of wages to the cent; on a joint return one spouse earns all wages.

## Rounding and tolerance

Federal lines keep their exact amounts (Schedule R lines 17 and 20 and what
follows keep fractions of a cent: 39.375, 0.075), and the Tax Table gives whole
dollars. Massachusetts entries are whole dollars. The test compares every line
exactly (tolerance 1e-6 for binary floating point), except the Massachusetts
line 11a amount before whole dollars: the derivation rounds each W-2 box to
the cent and the graph keeps the exact products, so that amount is compared
within one cent and the whole-dollar line 11a exactly.
