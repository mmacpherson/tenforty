# NJ-1040 resident cases for 2026

Independent derivation `aqx-2026-state-nj`, 2026-12-28. The deriver worked
from official publications without repository access or tax software.
The original LF CSV has 380 rows and 152 columns. Its SHA-256 is
`bbf764477aa0f6f7c4f05720f3de8b819cc83e9f91c53a2669b428c52d0efa7f`.
Verification reproduced the bytes and checked 92 hand values.

See the [NJ-1040 calculations and sources](../../../../docs/validation/state-fixtures/nj-2026.md)
for the common household facts, rounding and alternate readings. The first
29 columns through `share_rule` describe the cases. Blank amounts are skipped.
The test compares each reached main amount in its line map after a single
conversion to float, including explicit zeros. Alternate amounts and raw
pre-rounding diagnostics do not replace the main entries.

**Federal earned income.** The CSV's `fed_earned_income` is the deriver's
working figure. It omits the deductible half of self-employment tax on
`NJ26-C2-S-BUS+`, `NJ26-C2-J-BUS+`, `NJ26-C2-S-RENT-8K-BUS+8K` and
`NJ26-C2-J-RENT-8K-BUS+8K`. It sums $65,000 and $8,000. Worksheet B
also subtracts $8,000 × 0.9235 × 0.153 ÷ 2. The test does not compare
that column. Both amounts exceed the federal EIC limit. The test compares
`fed_eic` on the combined path and NJ line 58 wherever entered.

**Provisional rows.** A `PROV_` cell uses the November 24 draft federal EIC
table directly or through a transfer. All 50 affected returns have
`provisional-draft-eic` test IDs and are excluded from readiness evidence.

## Retirement supplement and corrections

Independent derivation `aqx-2026-state-nj-wsd`, 2026-12-28, from the
[2026 form](https://www.nj.gov/treasury/taxation/pdf/current/1040.pdf)
and [instructions](https://nj.gov/treasury/taxation/pdf/current/1040i.pdf),
pages 4, 19–21, 25, 31 and 54–63. The unmodified
[720 cases](wsd/cases.csv) verified byte for byte, including 110 hand
checks. SHA-256 is `272cb21ea89ff934cd22de55ae8a27d58d68267a52f4fe0387afa91733c15693`.

Use the primary's wages and pension, and the stated ownership of interest.
Compare the cents half-up entries (`_CU`) and use `_capB_CU` from line
28b onward for both J62-60 configurations. The graph carries D1 exactly
and subtracts D2 in cents before rounding 28b. Compare D1 with
`wsD1_exact`. The alternate worksheet rounds D1 first, giving the same
28b because D2 is already in cents. No property expenses apply, so line
42 equals line 39. See the state page for the whole-dollar limitation.

The January 2026 GIT-1 & 2 ownership examples supersede the original
`ALT_28A` and `WSD_CAP` main columns. The IDs in `SUPERSEDED` check
only lines through 27 and the qualifying pension. Exclude all 16 from
the agreement count and use the separate correction set for the ownership rules. The
younger-only cases also used the combined pension for their hypothetical
line B. That diagnostic is excluded. Their qualifying pension is zero.

## Retirement ownership and published examples

Independent derivation `aqx-2026-state-nj-git`, retrieved 2026-12-28.
[Bulletin GIT-1 & 2](https://www.nj.gov/treasury/taxation/pdf/pubs/tgi-ee/git1&2.pdf),
pages 19–30, SHA-256 `5a14720ac59c11ba38d8edfa5dd5082e63d712475940564297bba466370a4feb`.
The January 2026 edition illustrates an earlier year. Compare its rules
with the 2026 instructions on pages 21–22. See the state page for E06
and the recorded E09 conflict.

- [Published worked examples](bulletin/examples.csv) retain the 55 printed
  figures, facts, pages and quotations from 15 examples. The six unnamed
  column mappings are total taxable pension before exclusions.
- [Independent cases](bulletin/cases.csv) include 285 joint returns and
  15 reconstructions. The latter fill unstated facts as documented in
  `flags` and group residual unearned income on the NJ return alone.
  Only the transcribed figures are published evidence. Compare primary
  columns, keeping exact chart products. Exclude literal alternatives
  and hypothetical results below the filing threshold.

See [wage and retirement transfers](transfers/evidence.md) for unequal wage
boxes, separate IRA ownership, and pension basis recovery.
