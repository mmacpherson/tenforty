# PA-40 tax-exempt interest, incentive stock options and Schedule SP, 2024 and 2025

- Evidence kind: **Independent derivation** (blind, two models).
- Method: `cold-derive PA scenarios.md --name pa-sp-tei-iso`, 2026-12-16. Two
  open-weight models (DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash) each worked
  alone in a sandbox holding only the official sources below and the scenario
  text: no repository, no tenforty, no tax software. Run directory:
  `~/.local/state/tenforty/agent-runs/cold-pa-pa-sp-tei-iso-20261216T190108Z`.
- Agreement: both models gave the same figure for every reported line, every
  scenario and both years (120 figures). The comparer flagged only a missing
  duplicate key (one model reported Schedule SP line 16 but not the same
  amount again as "line 21").
- Checked against the cited rules by the implementer before use: PA-40 IN
  p. 4 (whole dollars, $0.50 up), Line 2 (interest on other states'
  obligations is PA-taxable; Pennsylvania and U.S. obligations exempt),
  PA Personal Income Tax Guide, Gross Compensation (incentive stock options
  are compensation at exercise), Schedule SP Section III line 2 and the
  Eligibility Income Tables 1 and 2 (SP IN p. 4; PA-40 IN p. 39).

## Sources

| File | Document |
| --- | --- |
| d84fa37a-2024_pa-40.pdf | 2024 PA-40 |
| fcd76486-2025_pa-40.pdf | 2025 PA-40 |
| de983ef2-2024_pa-40in.pdf | 2024 PA-40 instructions |
| e8996504-2025_pa-40in.pdf | 2025 PA-40 instructions |
| b402f78f-2024_pa-40sp.pdf | 2024 Schedule SP and instructions |
| cf8c6d0b-2025_pa-40sp.pdf | 2025 Schedule SP and instructions |
| 54cd6547-gross-compensation.html | https://www.pa.gov/agencies/revenue/forms-and-publications/pa-personal-income-tax-guide/gross-compensation |
| 04fcb704-tax-forgiveness.html | https://www.pa.gov/agencies/revenue/forms-and-publications/pa-personal-income-tax-guide/tax-forgiveness |

The file prefixes are the first eight hex digits of each document's SHA-256.

## Scenarios (as given to the models)

Common facts for every scenario: full-year Pennsylvania residents; nobody is a
dependent on another person's federal return; no PA-40 line 1b expenses, no
Schedule O deductions (line 10), no resident credit (line 22), no other credits,
no use tax. All compensation is ordinary W-2 wages, and the W-2 box 16 state
wages equal box 1. Dependent children listed are the filer's own children,
claimed as dependents on the filer's federal return. There is no other
Schedule SP eligibility income beyond what is stated.

For each scenario and each year report these figures, in whole dollars as the
forms require: PA-40 line 1a, line 2, line 9, line 11, line 12; Schedule SP
line 11 (total eligibility income), line 15 (decimal), line 16 (Tax
Forgiveness Credit, PA-40 line 21); and PA-40 line 12 minus line 21.

A. Single. Wages 60,000. Federal Form 1040 line 2a tax-exempt interest 4,000:
   2,500 of it is interest on municipal bonds issued by New Jersey, and 1,500
   is interest on bonds issued by a Pennsylvania municipality. No other
   interest.

B. Single. Wages (W-2 box 1) 50,000. During the year the filer exercised
   incentive stock options (ISOs) granted by the employer; the stock received
   is not subject to any restriction, and the filer still held it at year
   end. The spread at exercise (fair market value minus option price) was
   10,000. The employer did not include the spread in box 1 or box 16.

C. Single, no dependents. Wages 7,000.

D. Unmarried head of household with 2 dependent children. Wages 26,000.

E. Married filing jointly, no dependents. Wages 14,600. Interest on bonds
   issued by a Pennsylvania municipality 500 (federally tax-exempt).

F. Married filing jointly, 1 dependent child. Wages 23,700.

## Results (identical for 2024 and 2025, both models)

| Scenario | 1a | 2 | 9 = 11 | 12 | SP 11 | SP 15 | SP 16 = PA-40 21 | 12 − 21 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| A | 60,000 | 2,500 | 62,500 | 1,919 | 64,000 | 0 | 0 | 1,919 |
| B | 60,000 | 0 | 60,000 | 1,842 | 60,000 | 0 | 0 | 1,842 |
| C | 7,000 | 0 | 7,000 | 215 | 7,000 | 0.8 | 172 | 43 |
| D | 26,000 | 0 | 26,000 | 798 | 26,000 | 0.8 | 638 | 160 |
| E | 14,600 | 0 | 14,600 | 448 | 15,100 | 0.1 | 45 | 403 |
| F | 23,700 | 0 | 23,700 | 728 | 23,700 | 0.5 | 364 | 364 |

Arithmetic (from the models' records): A: 62,500 × 0.0307 = 1,918.75 → 1,919;
SP line 2 adds the 1,500 Pennsylvania bond interest only. B: line 1a = 50,000 +
10,000 spread. C: 214.90 → 215; Table 1, no children, 7,000 ≤ 7,000 → 80%;
215 × 0.8 = 172. D: 798.20 → 798; Table 1, two children, 26,000 ≤ 26,000 →
80%; 638.4 → 638. E: 448.22 → 448; Table 2, no children, 15,100 ≤ 15,250 →
10%; 44.8 → 45. F: 727.59 → 728; Table 2, one child, 23,700 ≤ 23,750 → 50%;
364.

The models' full notes and per-line citations are in the run directory
(`*/output/notes.md`, `*/output/submission.json`).
