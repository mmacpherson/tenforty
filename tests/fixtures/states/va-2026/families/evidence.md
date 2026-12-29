# Virginia household evidence for 2026

Independent derivation `aqx-2026-state-va-families`, retrieved 2026-12-29 UTC.
The unchanged 173-row CSV has SHA-256
`96f2a2b911cd22cd970ec53b8b115ed36ed9e1046877ec796d910da3bef1788a`.
The derivation archive contains the arithmetic, hand checks, source hashes
and alternative readings.

Use [Form 760](https://www.tax.virginia.gov/sites/default/files/taxforms/individual-income-tax/2026/760-2026.pdf)
and the [instructions](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2026-760-instructions.pdf),
pages 4, 10–14, 26–27 and 36. Count personal and dependent exemptions
at $930 and additional boxes at $800. The spouse adjustment and tax use
the rate schedule with whole-dollar rounding. Compare the populated
`c1_` and `c2_` chains separately. For each available election, compare
lines 23, 26, 27 and 28 with the corresponding `_sch_` cells. Payments
other than the refundable credit are zero. The comparison covers the
household return. A student's separate return is context for family income.

The five grids contribute 59, 44, 24, 17 and 13 computed households.
Four incompatible claims, seven missing answers and five disputed
separate-spouse EIC allocations are tested as refusals. Each computed
case supplies its claim counts. Parent filing and age benefits on other
returns are explicit scenario facts. The nonfiling parent's pension and
the claimed student's wages enter family income even when excluded from
the filer's own AGI.

Every row retains `provisional_columns`. Federal dependency under the
[draft 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
and the listed downstream cells remain provisional. Virginia arithmetic
is checked conditional on the supplied counts. These comparisons establish
no eligibility or readiness for dependent-driven results. Federal EIC uses
[Publication 596](https://www.irs.gov/pub/irs-pdf/p596.pdf), including
the separate-filer exception and printed EIC bands.
