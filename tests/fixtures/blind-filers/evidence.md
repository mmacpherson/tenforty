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

A second review, made on 2026-12-24 from primary sources only (state revenue
department forms and instructions, and the New Hampshire General Court statute
site; no tax software, no third-party calculator, no tenforty code or output),
researched the remaining state-years tenforty serves. It reads each
document's whole text for "blind" and, where there was no provision, the
standard deduction and exemption sections in full. Its findings, by page of
the PDF:

| State | Years | Document | Finding |
|---|---|---|---|
| AL | 2024, 2025 | Form 40 booklet p. 8; Form 40 p. 1 | No provision; the standard deduction chart is by AGI and filing status |
| AR | 2024, 2025 | AR1000F instructions p. 12 (line 7A) | $29 personal tax credit per blind filer or spouse |
| DC | 2024 | D-40 booklet (rev. 06/23/25) pp. 10, 14, 18 | $1,550 ($1,950 single, head of household) per box, Schedule S G-1 to line 18 |
| DC | 2025 | D-40 booklet pp. 4, 21, 51 | $1,600 ($2,000 single, head of household) per box |
| DE | 2024, 2025 | PIT-RES instructions p. 8 (line 21) | $2,500 per box, standard deduction only |
| HI | 2024, 2025 | N-11 instructions p. 20 | $7,000 disability exemption in place of the $1,144 personal exemption, with Form N-172 |
| IA | 2024, 2025 | IA 1040 expanded instructions pp. 6, 8, 9 | Federal taxable income is the starting point (line 2); $20 exemption credit per blind filer or, joint, spouse (Step 3b, line 8) |
| ID | 2024 | Form 40 instructions pp. 8-10 | $1,550 ($1,950 single, head of household) per box, worksheet line 5 to line 16; $10 PBF tax waived |
| ID | 2025 | Form 40 instructions (03-02-2026) pp. 10-12 | $1,600 ($2,000) per box; PBF waived |
| KY | 2024 | Schedule ITC (10-24) pp. 2, 7 | $40 personal tax credit per legally blind person, Form 740 line 17 |
| KY | 2025 | Schedule ITC pp. 2, 7; 740 packet (10-25) p. 14 | $40, the same |
| LA | 2024 | IT-540 instructions p. 3 (lines 6A, 6B, 10); 2024 tax table (IT540(2024)D13 TT) pp. 1, 3 | Additional exemption for blindness, read through the tax table column. The first review took the $1,000 from the 2025 instructions' repeal note (2025 p. 1) and did not locate the 2024 table. The PR #651 reviewer read the 2024 table (SHA-256 `f6be874f6ed059ebcbd6415a9ba2006364c29c9319727801daa4e657e365d986`): p. 1, $4,500 plus $1,000 per exemption over one (Single, Married/Sep); p. 3, $9,000 plus $1,000 per exemption over two (joint) |
| LA | 2025 | IT-540 instructions p. 1 | Repealed by Act 11 of the 2024 Third Extraordinary Session |
| MT | 2024, 2025 | Form 2 instructions 2024 p. 15, 2025 pp. 12-13 | No Montana provision; line 2 is the federal standard deduction |
| ND | 2024, 2025 | ND-1 booklet p. 13 (line 1b) | No North Dakota provision; starts from federal taxable income |
| NE | 2024 | 1040N booklet pp. 8-10 | Chart adds $1,950 single, head of household, $1,600 married per box (line 6) |
| NE | 2025 | 1040N booklet pp. 12-13 | $2,000 and $1,650 |
| NH | 2024 | DRA interest and dividends FAQ (exemptions); DP-10 (2024) p. 3 line 8 | The first review could not download either (revenue.nh.gov refused). The PR #651 reviewer read the FAQ ($1,200 for a blind resident, regardless of age) and the indexed DP-10 text (separate blind and spouse blind boxes on line 8) |
| NH | 2025 | RSA chapter 77 | Repealed effective January 1, 2025; no tax |
| NM | 2024, 2025 | PIT-ADJ instructions pp. 4-5; PIT-1 instructions pp. 21, 25 | PIT-1 line 12 is the federal standard deduction; PIT-ADJ line 13 exemption up to $8,000 per person 65 or older or blind, phased out by federal AGI |
| OK | 2024, 2025 | Form 511 packet pp. 8-10, 43 | $1,000 additional exemption per legally blind filer or spouse (line 11) |
| RI | 2024, 2025 | RI-1040 instructions p. 4 | No provision |
| UT | 2024, 2025 | TC-40 instructions pp. 10-11 | No Utah provision; the credit base (line 12) is the federal standard deduction; line 21 leaves the blind amount out |
| VT | 2024 | IN-111 instructions p. 7 | $1,200 per federal standard deduction box (line 4) |
| VT | 2025 | IN-111 instructions p. 7 | $1,250 |
| WV | 2024, 2025 | IT-140 booklet pp. 23, 29 | No provision (the only hit is an ABLE-account modification) |
| NC | 2023 | D-401 p. 14 | No provision, stated explicitly |
| OH | 2023 | IT 1040 instructions pp. 16-17 | No provision |
| PA | 2023 | PA-40 instructions p. 28 | No provision (only a blind employee's reader cost as a business expense) |
| NY | 2018-2023 | IT-201 instructions, line 34 table (2018-2020 p. 21, 2021 p. 19, 2022 p. 13, 2023 HTML edition) | No provision |
