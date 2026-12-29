# Special-rate capital gains, federal 2018-2025

`cases.csv` is copied unchanged from an independent derivation made on
2026-12-24 (IRS sources retrieved 2026-12-25 UTC). The deriving agent worked
only from IRS publications: it read no tenforty code, ran no tenforty backend
and saw no tenforty output. Nothing in the file was produced or adjusted from
tenforty. The conductor of this change reran the derivation's verification
(`derive.py sources . --verify`: `VERIFY OK`, 164 hand-worked case values, 19
hand-read Tax Table rows, 96 hand-read thresholds, 602 quoted-text checks)
before the file was copied. The only change is line endings: the derivation
wrote CRLF, and the repository stores every text file with LF
(`.gitattributes`). Every byte between line endings is the derivation's
(source SHA-256, CRLF:
`69334375a68d169d7801af638aec29f1e76157a56d0e6e4ec5b112bd0e2671a9`; with LF:
`7fb19303029c42ebef47e0f1cc290535da4c1312148bafdc6e39e5c18f3366fc`).

496 rows: 48 per year for 2018-2023 (Single and married filing jointly) and
104 per year for 2024-2025 (single, married filing jointly, married
filing separately and head of household). Each row is one return with W-2 wages, long-term capital gain (all
of it, part of it or none of it 28% rate gain or unrecaptured section 1250
gain), in some rows qualified dividends, and in 36 rows an incentive stock
option spread on Form 6251 line 2i. 412 rows take the Schedule D Tax
Worksheet, 84 the Qualified Dividends and Capital Gain Tax Worksheet
(controls). Every row lists every worksheet and form line in its own column,
with a `source_note`.

## Evidence kinds

- **Regular tax** (`regular_tax`, the `sdtw_*` and `qdcgtw_*` columns): an
  **independent derivation**, line by line, from the Schedule D Tax Worksheet
  in that year's Instructions for Schedule D, or from the Qualified Dividends
  and Capital Gain Tax Worksheet in the Form 1040 instructions. Tax on
  ordinary income below $100,000 is a **published table row** of the Tax
  Table; at or above $100,000 it follows the Tax Computation Worksheet.
- **Alternative minimum tax** (`f6251_*` columns, `amt`): an independent
  derivation from Form 6251 and its instructions, Part III as printed. The 36
  `g_amt_*` rows stipulate an incentive stock option spread on line 2i so that
  Part III decides the tax; two pairs straddle the first dollar of AMT.
- **Net investment income tax and Additional Medicare Tax** (`niit`,
  `addl_medicare`, the `f8960_*` and `f8959_*` columns): independent derivations from Forms 8960 and 8959, with W-2
  box 5 equal to box 1.
- **Total tax**: the sum of those lines; no credits or other taxes apply.

## Rounding and tolerance

The derivation keeps the Tax Computation Worksheet, the 15/20/25/28% taxes and
the AMT, NIIT and Additional Medicare Tax products in cents and does not apply
the optional whole-dollar rounding. NIIT and Additional Medicare Tax values
with a third decimal are rounded half-up to cents. The tests compare to half
a cent (`abs=0.005`), the most the published cents can differ from an exact
figure.

## Assumptions

W-2 box 5 Medicare wages equal box 1; for married filing jointly the wages
are the couple's combined wages. Filers are under 65, not blind and nobody's
dependent. Qualified dividends equal ordinary dividends where present. The
gains are net investment income. No Form 4952, Form 2555, section 1202
exclusion, loss or carryover enters any row.

## Sources

All 80 PDFs are final editions in the IRS prior-year archive,
`https://www.irs.gov/pub/irs-prior/<name>--<year>.pdf`, for each year
2018-2025: `i1040sd` (Instructions for Schedule D), `f1040sd`, `i1040gi`
(Form 1040 instructions: Tax Table, Tax Computation Worksheet, QDCGTW),
`f1040`, `f6251`, `i6251`, `f8960`, `i8960`, `f8959` and `i8959`. They were
retrieved 2026-12-25 UTC; the derivation keeps each file's URL, SHA-256,
retrieval time and Last-Modified header.

## What the rows found

In 2018-2025 the 25% and 28% rates take effect at the top of the 24% bracket
(worksheet line 19, line 18b in 2018), not at the 22%/24% edge: special-rate
gain below that point is taxed at ordinary rates. The `d_1250_at_22top` rows
therefore show the same tax as ordinary taxation, and `d_*_at_24top` cover the
edge.
