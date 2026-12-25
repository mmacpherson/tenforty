# Blind filers, federal 2018-2025

`cases.csv` is copied unchanged from an independent derivation made on
2026-12-24 (sources retrieved 2026-12-25 UTC). The deriving agent worked only
from IRS publications: it read no tenforty code, ran no tenforty backend and
saw no tenforty output. Nothing in the file was produced or adjusted from
tenforty. The conductor of this change reran the derivation's verification
(`derive.py --verify`: VERIFY PASSED) and recomputed every row's standard
deduction and taxable income before the file was copied. The only change is
line endings: the derivation wrote CRLF, and the repository stores every text
file with LF (`.gitattributes`). Every byte between line endings is the
derivation's (source SHA-256, CRLF:
`5d637d2ada26586ccfd9225171d4022937a4fad9d8f3eba87a2e2db07b9b28fb`; with LF:
`071d0d7843de73ad2ac9cddc82f891cbb110937d744950ec1301261c6733071a`).

180 rows: 21 per year for 2018-2023 and 27 per year for 2024-2025. Each row is
one return with W-2 wages only, no dependents, no other income, adjustments or
credits, a filer nobody can claim as a dependent, and taxable income under
$100,000.

## Evidence kinds

- **Standard deduction** (`standard_deduction`): a **published table row**,
  the "Standard Deduction Chart for People Who Were Born Before January 2, YYYY,
  or Were Blind" in that year's Form 1040 instructions (column: filing status;
  row: number of boxes checked), or the base amount printed on Form 1040 when
  no box is checked. `standard_deduction_source` names the PDF and page.
- **Tax** (`tax`): a **published table row**, the Tax Table row whose interval
  contains `taxable_income`, in the filing status column (qualifying surviving
  spouse uses the married filing jointly column, per the table's footnote).
  `tax_source` names the row, column, PDF and page.
- **The whole return** (`taxable_income`, `total_tax`): an **independent
  derivation** from those rows: taxable income = wages - standard deduction -
  the 2025 Schedule 1-A senior deduction; total tax = the Tax Table tax, with
  every other Form 1040 line zero for the reason each row's `source_note`
  gives (no QBI deduction, no AMT by the instructions' screening worksheet or
  Form 6251 line 5, no credits, no other taxes; for 2018, full-year health
  coverage).
- **2025 senior deduction** (`senior_deduction_2025`): an independent
  derivation from Schedule 1-A Part V (2025): $6,000 per person 65 or older,
  reduced by 6% of modified AGI over $75,000 ($150,000 married filing
  jointly), not allowed married filing separately. It depends on age only; a
  blind box never earns it.

## Sources

All federal sources are the final editions in the IRS prior-year archive,
retrieved 2026-12-25 between 00:18 and 00:21 UTC (2026-12-24 Pacific).

| Year | Form 1040 instructions | Form 1040 |
|---|---|---|
| 2018 | <https://www.irs.gov/pub/irs-prior/i1040gi--2018.pdf> (revised printing dated Mar 26, 2020) | <https://www.irs.gov/pub/irs-prior/f1040--2018.pdf> |
| 2019 | <https://www.irs.gov/pub/irs-prior/i1040gi--2019.pdf> (Jan 08, 2020) | <https://www.irs.gov/pub/irs-prior/f1040--2019.pdf> |
| 2020 | <https://www.irs.gov/pub/irs-prior/i1040gi--2020.pdf> (Rev. 4-2021) | <https://www.irs.gov/pub/irs-prior/f1040--2020.pdf> |
| 2021 | <https://www.irs.gov/pub/irs-prior/i1040gi--2021.pdf> (Dec 21, 2021) | <https://www.irs.gov/pub/irs-prior/f1040--2021.pdf> |
| 2022 | <https://www.irs.gov/pub/irs-prior/i1040gi--2022.pdf> (Jan 20, 2023) | <https://www.irs.gov/pub/irs-prior/f1040--2022.pdf> |
| 2023 | <https://www.irs.gov/pub/irs-prior/i1040gi--2023.pdf> (Dec 27, 2023) | <https://www.irs.gov/pub/irs-prior/f1040--2023.pdf> |
| 2024 | <https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf> (Dec 16, 2024) | <https://www.irs.gov/pub/irs-prior/f1040--2024.pdf> |
| 2025 | <https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf> (Feb 25, 2026) | <https://www.irs.gov/pub/irs-prior/f1040--2025.pdf> |

For 2025 also Schedule 1-A
(<https://www.irs.gov/pub/irs-prior/f1040s1a--2025.pdf>, instructions inside
the 2025 i1040gi, pp. 101-110) and Form 6251
(<https://www.irs.gov/pub/irs-prior/f6251--2025.pdf>).

## Rules the cases rely on

- Each box (filer 65 or older, filer blind, spouse 65 or older, spouse blind)
  adds a fixed amount: 2024 $1,950 unmarried / $1,550 married; 2025 $2,000 /
  $1,600 (married covers married filing jointly, married filing separately and
  qualifying surviving spouse). Every chart entry equals base + boxes x
  per-box amount for every year 2018-2025.
- Head of household, single and qualifying surviving spouse have no spouse
  boxes ("Don't check any boxes for your spouse if your filing status is head
  of household").
- Married filing separately: the spouse's boxes count "if your spouse had no
  income, isn't filing a return, and can't be claimed as a dependent on
  another person's return" (chart footnote 2019 onward; line instructions in
  2018). The married-filing-separately spouse cases assume that.
- Blindness: totally blind at December 31, or an eye doctor's statement of no
  better than 20/200 in the better eye with correction, or a field of vision
  of 20 degrees or less.

## Tolerance

Tax Table amounts are whole dollars, and the standard deduction and taxable
income of these returns are whole dollars, so each figure is compared within
half a cent (`abs=0.005`), which admits binary floating-point representation
and nothing a rounding rule could produce.

## State provisions

The same derivation researched 25 states' 2024 and 2025 resident instructions
for blindness provisions. Those findings decide which state returns record an
assumption (see `docs/state-facts.md`); they add no state expected value.
