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

## Limited Income Credit (line 29)

- Evidence kind: independent derivation, blind, by the same two models (`cold-derive`, run
  `cold-ma-ma-lic-20261216T214932Z`, 2026-12-16). Request:
  `~/.local/state/tenforty/agent-runs/requests/ma-limited-income.md`. Sources: the documents
  above, plus the 2024 Form 1 instructions copy whose tax table has a text layer (SHA-256
  b276bb1899422e587da1dbd64144672eab88b02f9392247609a82e9166ac4cdc).
- The models agreed on all 874 figures (23 scenarios, both years, identical across years). Each
  figure was also recomputed by hand from the line 29 worksheet and the printed table, with no
  difference.
- Tests: `tests/ma_form1_limited_income_credit_test.py`.

Rule (2024 instructions printed pp.12-14, 2025 pp.13-15): Single, head of household and joint
returns that do not qualify for No Tax Status may qualify when worksheet line 7 is not more than
$14,000 (Single), $25,200 (HoH) or $28,700 (joint), the last two plus $1,750 per dependent; both
models quote the limits as inclusive. Married filing separately is not eligible. Worksheet: line 1
worksheet line 7; line 2 the No Tax Status threshold; line 3 = 1 - 2; line 4 = line 28 less lines
25 and 26; line 5 = 10% of line 3; line 29 = line 4 - line 5, or 0 if line 4 is smaller.

Scenarios: wages only unless stated; one-earner joint returns; 6.2% and 1.45% withheld.

| | Status, dependents | Income | WS line 7 | L28 | WS line 3 | WS line 5 | L29 | L28 - L29 |
|---|---|---|---|---|---|---|---|---|
| L1 | Single | 8,001 | 8,001 | 149 | 1 | 0 | 149 | 0 |
| L2 | Single | 11,000 | 11,000 | 289 | 3,000 | 300 | 0 | 289 |
| L3 | Single | 14,000 | 14,000 | 426 | 6,000 | 600 | 0 | 426 |
| L4 | Single | 14,001 | 14,001 | 426 | 6,001 | 600 | 0 | 426 |
| L5 | HoH, 0 | 14,401 | 14,401 | 324 | 1 | 0 | 324 | 0 |
| L6 | HoH, 0 | 19,800 | 19,800 | 574 | 5,400 | 540 | 34 | 540 |
| L7 | HoH, 0 | 25,200 | 25,200 | 824 | 10,800 | 1,080 | 0 | 824 |
| L8 | HoH, 0 | 25,201 | 25,201 | 824 | 10,801 | 1,080 | 0 | 824 |
| L9 | HoH, 2 | 16,401 | 16,401 | 316 | 1 | 0 | 316 | 0 |
| L10 | HoH, 2 | 22,550 | 22,550 | 601 | 6,150 | 615 | 0 | 601 |
| L11 | HoH, 2 | 28,700 | 28,700 | 894 | 12,300 | 1,230 | 0 | 894 |
| L12 | HoH, 2 | 28,701 | 28,701 | 896 | 12,301 | 1,230 | 0 | 896 |
| L13 | MFJ, 0 | 16,401 | 16,401 | 316 | 1 | 0 | 316 | 0 |
| L14 | MFJ, 0 | 22,550 | 22,550 | 601 | 6,150 | 615 | 0 | 601 |
| L15 | MFJ, 0 | 28,700 | 28,700 | 894 | 12,300 | 1,230 | 0 | 894 |
| L16 | MFJ, 0 | 28,701 | 28,701 | 896 | 12,301 | 1,230 | 0 | 896 |
| L17 | MFJ, 2 | 18,401 | 18,401 | 309 | 1 | 0 | 309 | 0 |
| L18 | MFJ, 2 | 25,300 | 25,300 | 629 | 6,900 | 690 | 0 | 629 |
| L19 | MFJ, 2 | 32,200 | 32,200 | 969 | 13,800 | 1,380 | 0 | 969 |
| L20 | MFJ, 2 | 32,201 | 32,201 | 971 | 13,801 | 1,380 | 0 | 971 |
| L21 | Single | wages 9,000, interest 1,000 | 10,000 | 246 | 2,000 | 200 | 46 | 200 |
| L22 | HoH, 2 | wages 20,000, short-term gain 3,000 | 23,000 | 739 | 6,600 | 660 | 79 | 660 |
| L23 | MFS | 10,000 | 10,000 | 241 | — | — | 0 (ineligible) | 241 |

With wages-only income the worksheet credit reaches 0 before each upper limit, so these
scenarios do not show the limit acting on its own. A rule-derived case where it does (Single,
wages 6,000 and a short-term gain of 8,000 or 8,001: line 28 $736, credit $136 at line 7
$14,000, none at $14,001) is in the same test file, labelled as such.

## State facts and rounding (2026-12-16)

- Evidence kind: independent derivation, blind, by two open-weight models working alone
  (`cold-derive`, run `cold-ma-ma-facts-20261216T225514Z`): DeepSeek-V4.1-Flash-1017 and
  GLM-5.3-Flash. Request: `ma-facts.md`. Every figure below was rechecked by hand against the
  official text; the tests use these figures, never tenforty output.
- Sources: the four Form 1 and instruction captures above, the Schedule B captures above, and
  Schedule Y, 2024 (https://web.archive.org/web/20250901214039id_/https://www.mass.gov/doc/2024-schedule-y-other-deductions/download,
  SHA-256 68bb5dff…) and 2025 (https://web.archive.org/web/20260806122426id_/https://www.mass.gov/doc/2025-schedule-y-other-deductions/download,
  SHA-256 b28afcdd…). Rules used, both years: line 3 is W-2 box 16 for public employees with
  pension contributions (instructions, Line 3); line 9 is Schedule X line 7, not less than 0,
  and a net operating loss is never entered on Schedule X; line 14 is half of line 14a, not
  more than $4,000 ($2,000 married filing separately); Schedule Y line 9c is the Schedule A
  line 14 amount without household goods or used clothing, allowed without itemizing; line 2
  of the line 27 worksheet adds Schedule Y lines 2-9b and 10 only, so neither 9c nor line 14
  changes Massachusetts AGI; every line is in whole dollars, 50 cents up.
- Tests: `tests/ma_form1_facts_test.py` (`DERIVED`). Both models agree on every figure except
  M2 line 22: GLM used the row 23,600-23,650 ($1,181); line 21 of 23,600 is "more than 23,550
  but not more than 23,600", whose printed tax is $1,179 (published table row, both years,
  `tests/fixtures/ma_tax_table`). $1,179 is used.

Same figures in 2024 and 2025. Single filers unless stated; the standard federal deduction.

| | Facts | L3 | L9 | L14 | L16 | L19 | L22 | WS 7 | L28 | L29 | Owed |
|---|---|---|---|---|---|---|---|---|---|---|---|
| M1 | wages 30,000; 8z 2,500 (prize, executor fees) | 30,000 | 2,500 | 0 | 2,000 | 26,100 | 1,305 | 32,500 | 1,305 | 0 | 1,305 |
| M2 | wages 30,000; NOL deduction -3,000 | 30,000 | 0 | 0 | 2,000 | 23,600 | 1,179 | 30,000 | 1,179 | 0 | 1,179 |
| M3 | wages 6,000; short-term gain 8,000.40 | 6,000 | 0 | 0 | 459 | 1,141 | 56 | 14,000 | 736 | 136 | 600 |
| M4 | HoH, wages 25,200.49 | 25,200 | 0 | 0 | 1,928 | 16,472 | 824 | 25,200 | 824 | 0 | 824 |
| M5 | box 1 40,000, box 16 43,000 (city pension) | 43,000 | 0 | 0 | 2,000 | 36,600 | 1,830 | 43,000 | 1,830 | 0 | 1,830 |
| M6 | wages 50,000; cash gifts 2,000, clothing 300 | 50,000 | 0 | 0 | 4,000 | 41,600 | 2,080 | 50,000 | 2,080 | 0 | 2,080 |
| M7 | wages 9,000; cash gifts 1,000 | 9,000 | 0 | 0 | 1,689 | 2,911 | 146 | 9,000 | 146 | 46 | 100 |
| M8 | wages 8,200; cash gifts 500 | 8,200 | 0 | 0 | 1,127 | 2,673 | 134 | 8,200 | 134 | 114 | 20 |
| M9 | wages 60,000; rent 18,000 | 60,000 | 0 | 4,000 | 6,000 | 49,600 | 2,480 | 60,000 | 2,480 | 0 | 2,480 |
| M10 | MFS, wages 40,000; rent 6,000 | 40,000 | 0 | 2,000 | 4,000 | 31,600 | 1,580 | 40,000 | 1,580 | 0 | 1,580 |
| M11 | wages 30,000; rent 5,001 | 30,000 | 0 | 2,501 | 4,501 | 21,099 | 1,054 | 30,000 | 1,054 | 0 | 1,054 |
| M12 | wages 8,300; rent 6,000 | 8,300 | 0 | 3,000 | 3,635 | 265 | 14 | 8,300 | 14 | 0 | 14 |

No return qualifies for No Tax Status. M3 is the reviewer's rounding case: the gain enters
Schedule B as 8,000, so worksheet line 7 is exactly the $14,000 Single limit and the credit
applies. M7, M8 and M12 sit just above the No Tax Status threshold: charity and rent lower
line 28 but not worksheet line 7, so the credit is line 28 less 10% of the excess, and the
amount owed is the smaller of line 28 and that 10% (M7 $100, M8 $20, M12 $14).
