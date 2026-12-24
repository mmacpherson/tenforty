# W-2 households with Form 8880 through Form 1040 line 24a

**Independent derivation.** Claude used the final 2026 forms and the
[Publication 1040 table](../federal_tax_table/irs_tax_table_2026.csv)
transcribed independently of the implementation. The [26 cases](cases.csv)
cover Single (H01–H13) and joint (H14–H26) households. Fields beginning
with `F` are Form 8880 lines. Suffixes `a` and `b` identify the filer and spouse.

## Facts assumed

These [Single](../wages-2026/admission.md) and
[joint](../joint-wages-2026/evidence.md) wage households claim only the
Form 8880 credit. Each owner is 18 to 64, is neither a student nor claimed
as a dependent and has no line 8 adjustment. For each owner, Roth IRA
contributions go on line 1 and W-2 box 12 code D deferrals on line 2.
Box 1 already excludes those deferrals. Box 5 in these examples equals
box 1 plus the deferral.

## Arithmetic

- Form 1040 line 11a equals combined box 1. For line 15 subtract $16,100
  (Single) or $32,200 (joint) from line 11b and floor at zero. Read line 16
  from the Tax Table. Line 17 is zero, so line 18 equals line 16.
- Form 8880 line 3 adds lines 1 and 2. Count distributions from joint years
  in both columns and others only for their owner. Line 4a is `shared + onlyA`
  and line 4b is `shared + onlyB`.
- Subtract line 4 from line 3 and floor at zero on line 5. Cap line 6 at
  $2,000 per column. Sum the columns on line 7 and stop if zero.
- Line 8 equals Form 1040 line 11a. Read line 9 from the table with an
  exclusive lower and inclusive upper bound. Stop if zero.
- Multiply line 7 by line 9 without rounding on line 10. The Credit Limit
  Worksheet for line 11 subtracts Schedule 3 lines 1–3, 6d and 6l (all zero)
  from Form 1040 line 18. Carry the smaller of lines 10 and 11 to line 12
  and Schedule 3 line 4.
- Schedule 3 line 8 equals line 4 here. Form 1040 lines 20 and 21 equal
  Schedule 3 line 8. Subtract line 21 from line 18 and floor at zero for
  line 22. Line 23 is zero, so line 24a equals line 22.

H02 and H03 stop on line 7. H13 and H26 stop on line 9. The `stop` column
records why. Later Form 8880 lines remain blank. Schedule 3 line 4 is zero.

## Admission and replay

Select the household by filing status. An explicit request for the credit
uses the household's `saver_credit` confirmation lists, required amounts and
`inactive_saver_zero` instead of the no-credit lists. Inherit the other wage
rules, including the explicit ordinary tax method and the zero AMT and
Additional Medicare Tax checks. Require all applicable amounts, including
explicit zeros, in nonnegative whole cents. Supply both W-2 boxes separately.
The box 5 relationship above describes these examples only.

Each owner must affirm eligibility, including the noncontributing spouse
in H17. This test scope excludes mixed eligibility even when one spouse
could claim. Supply counted prior distributions after exclusions. The
shared amount is from 2025 filed jointly. Owner-only amounts on joint
returns are from 2024 filed separately. No distribution adds current income.

Both evaluators compare completed lines to the CSV. Binary64 spacing is
under $0.00000000002 for the amounts here. The $0.00000001 absolute
tolerance allows arithmetic noise and remains well below a cent.
The graph restores cent precision on line 5 before checking for a zero
base. The Rust test also splits H03's zero net into equal contributions
and distributions to exercise binary cancellation.

Run `make spec-test` and
`uv run --no-sync pytest tests/saver_households_2026_test.py --require-graph`.
To regenerate only the prepared inputs after `make spec-development`, run

```sh
cd tenforty-spec
cabal exec -- ghc-9.12.4 -XGHC2021 -XOverloadedStrings -itest -iforms \
  -e SaverHouseholds2026.writeReplay test/SaverHouseholds2026.hs
```

## Independent case notes

Claude read all line 16 amounts from the verified table transcription and
rechecked the rows beginning at 3,400, 3,800, 8,150, 18,900, 27,800 and
32,800 against the PDF.

| Case | Publication 1040 (2026), pp. 2–13, lower inclusive and upper exclusive |
|---|---|
| H01 | L16 Tax Table row 3400 to 3450 Single. tax limit binds |
| H02 | L16 Tax Table row 18900 to 18950 Single. distributions exceed contributions |
| H03 | L16 Tax Table row 18900 to 18950 Single. no contributions |
| H04 | L16 Tax Table row 18900 to 18950 Single |
| H05 | L16 Tax Table row 8100 to 8150 Single |
| H06 | L16 Tax Table row 8150 to 8200 Single |
| H07 | L16 Tax Table row 8150 to 8200 Single |
| H08 | L16 Tax Table row 10100 to 10150 Single |
| H09 | L16 Tax Table row 10150 to 10200 Single |
| H10 | L16 Tax Table row 10150 to 10200 Single |
| H11 | L16 Tax Table row 24100 to 24150 Single |
| H12 | L16 Tax Table row 24150 to 24200 Single |
| H13 | L16 Tax Table row 24150 to 24200 Single |
| H14 | L16 Tax Table row 3800 to 3850 joint. tax limit binds |
| H15 | L16 Tax Table row 27800 to 27850 joint |
| H16 | L16 Tax Table row 27800 to 27850 joint. owner swap of the previous case |
| H17 | L16 Tax Table row 32800 to 32850 joint |
| H18 | L16 Tax Table row 16250 to 16300 joint |
| H19 | L16 Tax Table row 16300 to 16350 joint |
| H20 | L16 Tax Table row 16300 to 16350 joint |
| H21 | L16 Tax Table row 20250 to 20300 joint |
| H22 | L16 Tax Table row 20300 to 20350 joint |
| H23 | L16 Tax Table row 20300 to 20350 joint |
| H24 | L16 Tax Table row 48250 to 48300 joint |
| H25 | L16 Tax Table row 48300 to 48350 joint |
| H26 | L16 Tax Table row 48300 to 48350 joint |

## Sources

Retrieved 2026-12-24 UTC. Source digests are recorded with the
[Form 8880](../form8880-2026/evidence.md) and
[Form 1040](../ordinary-1040-2026/evidence.md) fixtures.

- [Form 8880](https://www.irs.gov/pub/irs-pdf/f8880.pdf), pp. 1–2, lines 1–12 and Credit Limit Worksheet.
- [Schedule 3](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf), p. 1, lines 4 and 8.
- [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf), pp. 1–2, lines 1a–24a and standard deduction margin.
- [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf), pp. 2–13, Tax Table.
