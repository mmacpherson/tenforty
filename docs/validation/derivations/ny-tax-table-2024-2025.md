# New York State Tax Table, 2024 and 2025: how the published rows are priced

The tables are parsed by `scripts/parse_ny_tax_table.py` from the
Department's IT-201 tax table pages into `tests/fixtures/ny_tax_table/` (each
CSV header records the URL, SHA-256 and retrieval date), and
`tests/ny_it201_tax_table_test.py` checks every row for all five filing
statuses, plus the page's worked example (joint, line 38 of $38,275, tax
$1,773).

Rows are half-open ("at least ... but less than"). The opening rows 0-13,
13-25 and 25-50 are printed amounts; from $50 the rows are $50 wide and priced at
their midpoint, rounded half up, on the New York State tax rate schedule
(IT-201-I p. 33), with one exception found by comparing every row:

- Single and married filing separately, and head of household: every row
  equals the printed schedule (whole-dollar bases) at the row midpoint.
- Married filing jointly and qualifying surviving spouse: the 5.25% bracket
  ($23,600 to $27,900) is priced from a base of $976.25, the bracket integral
  ($686 + 4.5% x $6,450), where the schedule prints $976. Twenty-two rows in
  each year are $1 higher than the printed base gives: 23600-23650, 23850-23900,
  24000-24050, 24250-24300, 24400-24450, 24650-24700, 24800-24850,
  25050-25100, 25200-25250, 25450-25500, 25600-25650, 25850-25900,
  26000-26050, 26250-26300, 26400-26450, 26650-26700, 26800-26850,
  27050-27100, 27200-27250, 27450-27500, 27600-27650, 27850-27900. Every
  other joint row agrees with both bases.

The graph prices the table to match the published rows. Taxable income of
$65,000 or more (with New York AGI of $107,650 or less) uses the rate schedule
with its printed bases. The official cases S85 (single, the 5.5% bracket from
the printed $600 base) and N9 and N10 (blind derivations) confirm it.
