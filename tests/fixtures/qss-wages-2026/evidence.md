# Qualifying surviving spouse wages, 2026

Claude independently derived these cases on 2026-12-24 from the IRS sources below,
without tenforty code or results. A second calculation checked line 24a for all
26 admitted rows. The CSVs preserve the source derivation's amounts. Blank lines
on refused cases are unavailable. The six rows in controls.csv are outside the
household scope and test individual calculations separately.

## Scope and eligibility

[Publication 501 (2025), pp. 10–11](https://www.irs.gov/pub/irs-pdf/p501.pdf)
and the [draft 2026 Form 1040 instructions, PDF p. 19](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
describe the eligibility tests. Recheck when final 2026 instructions appear.
The filer could file jointly in the year of death (2024 or 2025), did not
remarry through 2026 and paid over half the cost of keeping up the home.
This subset requires a child or stepchild actually claimed among the one
to three eligible children under 17, living in that home with the filer all year.
Ordinary temporary absences count. Cases relying on the birth, death, adoption,
placement, kidnapping or dependency exceptions are outside this subset.

One W-2 supplies separate amounts for boxes 1 and 5. Box 1 is the only income.
The filer confirms no additional deductions, including line 12f charity and
Schedule 1-A tips, overtime, car loan interest and senior deductions. No other
credits apply, including the care credit on Schedule 3 line 2. The endpoint is
total tax before payments and refundable credits.

## Independent arithmetic

- [Publication 1040, pp. 16 and 24–27](https://www.irs.gov/pub/irs-pdf/p1040.pdf)
  and [Rev. Proc. 2025-32 §4.06](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
  give nonjoint EIC cutoffs of $51,593, $58,629 and $62,974 for one, two and
  three children. Use the highest as a conservative common floor. The $70,244
  group checks that crossing the joint cutoff does not change this result.
- Subtract the $32,200 standard deduction from box 1, flooring at zero
  ([Form 1040, p. 2](https://www.irs.gov/pub/irs-pdf/f1040.pdf)). The ordinary
  route is explicitly supplied. Below $100,000 use the printed joint column of
  Publication 1040, pp. 2–13. Otherwise use Section B on p. 14, 12% less $496
  through $100,800 and 22% less $10,576 for the remaining admitted rows.
- [Form 6251, lines 1–11](https://www.irs.gov/pub/irs-pdf/f6251.pdf) adds
  back the deduction. Apply 26% to wages above $140,200. The excess over
  regular tax, floored at zero, is zero throughout. [Form 8959, lines 1–12](https://www.irs.gov/pub/irs-pdf/f8959.pdf)
  uses the filer's own box 5 and a $200,000 threshold. Both boxes have
  independent $200,000 scope ceilings.
- [Schedule 8812, lines 1–14](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf)
  gives $2,200 per eligible child. Subtract 5% of AGI above $200,000 after
  rounding the excess up to a multiple of $1,000. Cap at supplied line 13,
  stipulated equal to Form 1040 line 18. The [draft worksheet A, p. 5](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf)
  is provisional. Line 19 takes the credit. Subtract from line 18 with a zero
  floor to get line 22 and, with line 23 zero, line 24a.
- C1 isolates the Schedule 8812 phaseout. C2 checks only the excess on
  [Form 8960 line 15](https://www.irs.gov/pub/irs-pdf/f8960.pdf) at $199,000
  wages plus interest around $51,000. The $250,000 threshold comes from the
  [2025 instructions](https://www.irs.gov/pub/irs-pdf/i8960.pdf) and
  [draft 2026 instructions](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf).
  The development household excludes interest.

Keep unrounded products. The absolute tolerance of $0.00000001 covers binary64
representation and arithmetic in dollar amounts through $250,000. Admission
and the choice of table row or worksheet are checked at the cent boundaries.
