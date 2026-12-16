# Massachusetts Form 1 — line 27 worksheet, mixed income, exemptions (2024 and 2025)

- Evidence kind: independent derivation, blind, by two open-weight models working alone
  (`cold-derive`, run `cold-ma-ma-graph-b72-40-20261216T185821Z`, 2026-12-16):
  DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash. Each saw only the official documents below and
  the scenario text; no repository, no tenforty output.
- Only figures on which both models agree are used as expected values, and only after the
  cited rule was checked against the official text (below). Disagreements are listed.
- Tests: `tests/ma_form1_worksheets_test.py`.

## Sources given to the models

| Document | URL | SHA-256 |
|---|---|---|
| 2024 Form 1 | https://web.archive.org/web/20250901214533id_/https://www.mass.gov/doc/2024-form-1-massachusetts-resident-income-tax-return/download | dbc084ac0bed161e969b282020ee5435dd6e89b0c20df2f0d1d1e350f2597cf3 |
| 2024 Form 1 instructions | https://web.archive.org/web/20251209024300id_/https://www.mass.gov/doc/2024-form-1-instructions/download | 5d40d38a90e7a85f40d11ffcc1288da791c0ab74b82c37a6f9ce304d6a0736c7 |
| 2025 Form 1 | https://web.archive.org/web/20260911192930id_/https://www.mass.gov/doc/2025-form-1-massachusetts-resident-income-tax-return/download | 0bb62498fda14b515084b83fb4467f379f17d08a712f6390b1cd2fceecb04a07 |
| 2025 Form 1 instructions | https://web.archive.org/web/20260925234039id_/https://www.mass.gov/doc/2025-form-1-instructions/download | f99acc9db3a4c83da890b7e2a26fd310f1a0ec6fa9e2744e4f975e32f64dd2cd |
| 2024 / 2025 Schedule B | archive captures 20250901214304 / 20260806122419 of the mass.gov URLs | 5c9f16c5… / 4b3d348c… |
| 2024 / 2025 Schedule D | archive captures 20250901213919 / 20260806122412 of the mass.gov URLs | 1d115790… / 96713c96… |
| M.G.L. c.62 §2 | https://malegislature.gov/Laws/GeneralLaws/PartI/TitleIX/Chapter62/Section2 | eb089070… |

The 2024 instruction capture given to the models has a blank tax-table page, so neither model
could read the 2024 table; no line 22 figure from this run is used. The tax table is tested
separately against rows parsed from the official booklets (`tests/fixtures/ma_tax_table`, the
2024 copy with SHA-256 b276bb18…, whose p.36 has a text layer).

## Scenarios

Full-year residents; W-2 box 1 = box 16; Social Security and Medicare withheld at exactly 6.2%
and 1.45%; one-earner joint returns; interest from a non-Massachusetts bank, not from U.S. or
Massachusetts obligations; ordinary dividends; capital gains from Form 8949 stock sales, no
collectibles, no carryovers; no Schedule Y, no itemizing, nobody blind.

| | Status | Facts |
|---|---|---|
| S1 | Single | wages 7,500; ordinary dividends 100 |
| S2 | Single | wages 6,000; interest 1,500; short-term gain 400 |
| S3 | Single | wages 7,000; long-term gain 1,500 |
| S4 | MFJ, 2 dependents | wages 18,000; interest 500 |
| S5 | HoH, 1 dependent, filer 65+ | wages 30,000 |
| S6 | MFJ, 3 dependents, both 65+ | wages 60,000 |
| S7 | Single | wages 30,400 |
| S8 | Single | wages 5,000; interest 2,500; short-term loss 3,000; long-term gain 1,000 |
| S9 | Single | wages 3,000; interest 6,000; long-term gain 2,000 |
| S10 | HoH, 2 dependents | wages 20,000; ordinary dividends 300; short-term gain 250 |

## Agreed figures (identical in 2024 and 2025)

| | L2b | L2g | L10 | L20 | Sch B 35 | Sch D 19 | Sch D 21 | L23 tax | L24 tax | Worksheet line 7 | L27 | L28 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| S1 | 0 | 4,400 | 7,500 | 100 | 100 | 0 | 0 | 0 | 0 | 7,600 | yes | 0 |
| S2 | 0 | 4,400 | 6,000 | 1,500 | 1,900 | 0 | 0 | 34 | 0 | 7,900 | yes | 0 |
| S3 | 0 | 4,400 | 7,000 | 0 | 0 | 1,500 | 1,500 | 0 | 75 | 8,500 | no | — |
| S4 | 2,000 | 10,800 | 18,000 | 500 | 500 | 0 | 0 | 0 | 0 | 18,500 | no | — |
| S8 | 0 | 4,400 | 5,000 | 500 | 500 | 0 | 0 | 0 | 0 | 5,500 | yes | 0 |
| S9 | 0 | 4,400 | 3,000 | — | 6,000 | 2,000 | 2,000 | 0 | 100 | 11,000 | no | — |
| S10 | 2,000 | 8,800 | 20,000 | 300 | 550 | 0 | 0 | 21 | 0 | 20,550 | no | — |

Also agreed: S6 L2b 3,000; S9 L19 0 and Schedule D line 20 0.

Rules checked against the official text: worksheet lines 1-7 and the line 27 thresholds (2025
instructions PDF pp.13-14: Single $8,000; joint $16,400 and head of household $14,400, plus
$1,000 per dependent; line 7 "less than or equal to" qualifies); Schedule B lines 20, 22, 25, 35;
Schedule D lines 19-22; line 2b $1,000 per dependent.

## Disagreements and figures not used

- **Line 11 (all wage scenarios but S5-S7 at the cap).** GLM entered only the 6.2% Social Security
  tax; the line 11 instruction says to add Medicare tax withheld. DeepSeek's figures follow the
  instruction. Lines 16-22, 28a and 28 differ accordingly and are not used.
- **Line 2c, age 65 or over (S5, S6).** Both models entered $1,700 per person, which is what the
  text layer of Form 1 page 1 yields for line 2c in both 2024 and 2025 ("× $1,700 = 2c"). The page
  image prints "× $ 700 = 2c" in both years (rendered at 400 dpi from the archived Form 1 PDFs
  above, SHA-256 dbc084ac… and 0bb62498…, 2026-12-16): the "1," is a text-extraction artifact. The
  Form 1 instructions (2024 and 2025, line 2c: "Multiply that total by $700") and M.G.L. c.62
  §3.B(b) ("an additional exemption of seven hundred dollars") agree on $700, and so does the
  graph. The S5/S6 lines that depend on 2c are not used.
- **Line 29, Limited Income Credit (S3, S4, S9, S10).** The models differ; line 29 is a credit
  after line 28 and is not computed by either backend.
