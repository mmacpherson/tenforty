# Illinois IL-1040 line 2, lines 5-7 and Schedule ICR, 2024 and 2025

Evidence kind: **Independent derivation**. Derived 2026-12-18 from the
official documents listed below only, with no tenforty code or output. Two
models worked separately, DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash, in two
cold-derive runs:

- `cold-il-il-no-surprises-20261218T211247Z`, 2024 and 2025;
- `cold-il-il-no-surprises-2025-20261218T211834Z`, 2025 again.

The first run had no 2025 IL-1040 or 2025 instructions in its sandbox. Both
models said so and used the 2024 exemption amount for 2025, so its 2025
figures are not used. The second run had the 2025 documents. The agent that
wrote the tests (Claude Opus 5.5) also derived every figure by hand from the
same documents before the runs.

- All twelve case-years agree. The 2024 figures of the first run, the 2025
  figures of the second run and the hand derivation give the same value on
  every line below.
- The tool's mismatch counts are naming only. In the first run, DeepSeek left
  the Schedule ICR lines of E2 blank; those lines are moot above the income
  limit. In the second run, one model wrote `icr_line_4f` and the other
  `schedule_icr_line_4f`. The values agree.
- DeepSeek gave one alternate for E1 2025: no credit if "owns and lives in an
  Illinois home" does not establish prior-year ownership. The scenario means
  that it does: same home, both years, as in C. The primary reading is used.
- Disclosure: before the hand derivation of case A, the test author had seen
  tenforty's 2025 tax for the same inputs ($3,027) while trying the new code.
  Both model runs derived that value blind.

Sources:

| Document | URL | SHA-256 |
|---|---|---|
| 2024 IL-1040 instructions | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2024/individual/il-1040-instr.pdf | `c9aed90b39f414a5de5cfd8a55c74df1600e2e8afefac1186efbc62cb9309f3b` |
| 2024 IL-1040 | https://web.archive.org/web/20250404044141id_/https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040.pdf | `991c5022116d4163bcb32167fac837f8ca5dddd5890178f7969d951844b0d194` |
| 2024 Schedule M instructions | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2024/individual/il-1040-schedule-m-instr.pdf | `763c65e45c52f76be15087db4f2dce4e1792de2a6445267493918889bab311aa` |
| 2024 Schedule ICR instructions | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2024/individual/il-1040-schedule-icr-instr.pdf | `d4686ef47b2b05e58741ec036988074623fde4f96a8465ab2f3d8c4993abc0b3` |
| 2025 IL-1040 instructions (retrieved 2026-12-18; the 2025 edition) | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-instr.pdf | `e888e819a62d34fba51dae317960c9bb5e12889d21d153ac78ab6bd67646d35a` |
| 2025 IL-1040 | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040.pdf | `7af662f99b31f6aa0d00df5ae93c2a50c4c15e01a0c1dcf5f722fc0bde0799cd` |
| 2025 Schedule IL-E/EITC | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-schedule-il-e-eic.pdf | `1b3f6bf8d9e54cbb98001f75eb7031e908a2bbf837ac1bbe8c877c656ca41695` |
| 2025 Schedule M instructions | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2025/individual/il-1040-schedule-m-instr.pdf | `e3ad7eb4649eb2ebcc0c1e7dde0bc8c8e924ca2111afc5b06a71d8c68d6bc375` |
| 2025 Schedule ICR instructions | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-schedule-icr-instr.pdf | `4176311e9e6ef5bac7b19653c269b97ea5147c200329b2c29449567f2a156dfc` |
| 2025 Schedule ICR | https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-schedule-icr.pdf | `30d34605e1ce9b46238fb8e900e7157f8065125787ac42e2f97989b5055a823e` |
| Publication 120, Retirement Income | https://tax.illinois.gov/content/dam/soi/en/web/tax/research/publications/pubs/documents/pub-120.pdf | `c264ca07fb3c12330fa89250079ffa9101d02d2d662d01e92cccf7a0b2bf5e36` |

Common facts: full-year residents, U.S. citizens, nobody claimable as a
dependent or blind, no Schedule M items but those stated, no recapture, no
Schedule CR, 1299-C or volunteer emergency worker credit. Federal AGI is
given.

| Case | Facts | tenforty inputs | Year | Line 9 | Line 10 | Line 11 | Line 12 | Line 16 | Line 19 |
|---|---|---|---|---:|---:|---:|---:|---:|---:|
| A | Single; wages 60,000; line 2a 5,000: 4,000 from a multi-state municipal bond fund, 1,000 from IHDA bonds held directly | `tax_exempt_interest=5000`; `taxable_exempt_interest=4000`, `property_tax_paid=0` | 2024 | 64,000 | 2,775 | 61,225 | 3,031 | 0 | 3,031 |
| A | | | 2025 | 64,000 | 2,850 | 61,150 | 3,027 | 0 | 3,027 |
| B | Joint, both 67; wages 80,000; taxable Social Security 12,000; IRA distribution 10,000; unemployment 3,000; AGI 105,000 | `schedule_1_income=25000`, both age flags; `taxable_other_income=3000`, `property_tax_paid=0` | 2024 | 83,000 | 7,550 | 75,450 | 3,735 | 0 | 3,735 |
| B | | | 2025 | 83,000 | 7,700 | 75,300 | 3,727 | 0 | 3,727 |
| C | Head of household, one dependent child age 10 at an Illinois nonpublic school; wages 70,000; property tax 5,500 on the home; tuition 4,000 | `num_dependents=1`; `property_tax_paid=5500`, `k12_education_expenses=4000` | 2024 | 70,000 | 5,550 | 64,450 | 3,190 | 1,025 | 2,165 |
| C | | | 2025 | 70,000 | 5,700 | 64,300 | 3,183 | 1,025 | 2,158 |
| D | Single; wages 60,000; taxable interest 2,000 including 800 of Treasury note interest; Illinois refund 400 and another state's refund 300, both itemized before; AGI 62,700 | `taxable_interest=2000`, `schedule_1_income=700`; `taxable_other_income=0`, `other_subtractions=800`, `property_tax_paid=0` | 2024 | 61,200 | 2,775 | 58,425 | 2,892 | 0 | 2,892 |
| D | | | 2025 | 61,200 | 2,850 | 58,350 | 2,888 | 0 | 2,888 |
| E1 | Joint, no dependents; wages and AGI 500,000; property tax 10,000 on the home | `property_tax_paid=10000` | 2024 | 500,000 | 5,550 | 494,450 | 24,475 | 500 | 23,975 |
| E1 | | | 2025 | 500,000 | 5,700 | 494,300 | 24,468 | 500 | 23,968 |
| E2 | E1 with AGI 500,001 | `property_tax_paid=10000` | 2024 | 500,001 | 0 | 500,001 | 24,750 | 0 | 24,750 |
| E2 | | | 2025 | 500,001 | 0 | 500,001 | 24,750 | 0 | 24,750 |

Arithmetic:

- A: line 2 = 5,000 (all of line 2a); line 7 = 1,000 (Schedule M line 34, IHDA
  bonds held directly); fund dividends stay taxed ("income from these
  obligations is not exempt if you own them indirectly through owning shares
  in a mutual fund"). 2025: 61,150 × 4.95% = 3,026.93 → 3,027.
- B: line 5 = 12,000 + 10,000 = 22,000; unemployment stays (Schedule M
  instructions: unemployment compensation "is fully taxable to Illinois").
  Line 10 = 2 × base + 2 × 1,000. 2024: 75,450 × 4.95% = 3,734.78 → 3,735.
- C: line 10 = base + one dependent. Schedule ICR: 4g = 5,500 × 5% = 275;
  line 5 = 275; 7c = 4,000 − 250 = 3,750; 7d = lesser of 937.50 and 750 = 750;
  line 8 = 750; line 16 = 1,025. 2025: 64,300 × 4.95% = 3,182.85 → 3,183.
- D: line 6 = 400 (Illinois refund); line 7 = 300 (Schedule M line 25, other
  state's refund) + 800 (Schedule M line 22, Treasury interest) = 1,100.
- E1/E2: the income exceptions use federal AGI "greater than $500,000" for a
  joint return, for both the exemption (instructions p. 8) and Schedule ICR
  (p. 9). E1 2025: 494,300 × 4.95% = 24,467.85 → 24,468. E2: 500,001 × 4.95%
  = 24,750.05 → 24,750.

How tenforty's inputs express these rules: `taxable_exempt_interest` is line
2a less Schedule M lines 34-35; `taxable_other_income` is the part of federal
other income not subtracted on lines 5-7; `other_subtractions` is the rest of
line 7.

Pinned by `tests/il_1040_facts_test.py::test_derived_returns`.
