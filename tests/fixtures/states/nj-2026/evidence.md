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
