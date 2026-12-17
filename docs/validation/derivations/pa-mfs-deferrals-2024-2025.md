# PA-40 Schedule SP for married filing separately, and elective deferrals, 2024 and 2025

- Evidence kind: **Independent derivation** (blind, two models), checked
  against the published Eligibility Income Tables (**Published table row**).
- Method: `cold-derive PA pa-mfs-deferrals.md --name pa-mfs-deferrals`,
  2026-12-16. Two open-weight models (DeepSeek-V4.1-Flash-1017 and
  GLM-5.3-Flash) each worked alone in a sandbox holding only the official
  sources below and the scenario text: no repository, no tenforty, no tax
  software. Run directory:
  `~/.local/state/tenforty/agent-runs/cold-pa-pa-mfs-deferrals-20261216T215821Z`;
  request `~/.local/state/tenforty/agent-runs/requests/pa-mfs-deferrals.md`.
- Agreement: both models gave the same figure for all 126 reported figures.
- Implementer's check against the forms (2026-12-16): every figure was
  re-derived from the rules below. Six of seven scenarios stand as the models
  gave them. **Scenario I is corrected**: both models took the
  no-dependent row of Table 1 (7,000 → 80%) although the scenario has one
  dependent child and the DeepSeek record itself quotes that row
  ("1 dependent child: $16,000 … 100%"). On the 1-child row, 7,000 does not
  exceed $16,000, so the decimal is 1.0 and the credit is the whole 215.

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
The PDFs are the same files as in `pa-sp-tei-iso-2024-2025.md`.

## Rules used

- Whole dollars, $0.50 and over up (PA-40 IN p. 4, "Rounding Numbers").
- Elective deferrals are PA compensation: "The contributions you make to your
  employer's sponsored retirement plan are PA-taxable compensation, even if
  your contributions are not taxable for federal purposes or included in the
  state wages shown on your W-2" (PA-40 IN, Line 1a); the Gross Compensation
  guide says contributions under a cash or deferred arrangement to a 401(k)
  or 403(b) plan "are not excludable from the employee's Pennsylvania income".
- Schedule SP Section I: oval 2 "Separated – use Column A … only if (a) you
  are separated pursuant to a written agreement or (b) you were married, but
  separated and lived apart for the last six months of the year"; oval 3b
  "Married and filing separate PA tax returns". Section III: "Married
  taxpayers filing separately … use Columns B and C, and Eligibility Income
  Table 2. Single filers, qualifying separated filers … use Column A and
  Eligibility Income Table 1." Table 2 is headed "Married Claimants, even if
  filing separately".

## Scenarios (as given to the models)

Full-year residents; wages are the only income; no deductions or credits;
dependent children are the filer's own. Figures are for the filer.

G. MFS, living together; filer wages 7,000, spouse wages 7,000; no dependents.
H. MFS, separated under a written agreement; filer 7,000, spouse 7,000.
I. MFS, lived apart all of the last six months; filer 7,000, spouse 20,000;
   one dependent child.
J. MFS, living together; filer 40,000, spouse 0.
K. Single; W-2 box 1 50,000; 401(k) deferrals 5,000 (box 16 55,000).
L. MFJ; box 1 90,000; 403(b) deferrals 6,000 (box 16 96,000).
M. Single; box 1 6,000; 401(k) deferrals 1,000 (box 16 7,000).

## Results (identical for 2024 and 2025)

| Scenario | 1a = 9 = 11 | 12 | 19b | SP 11 | Table | SP 15 | SP 16 = PA-40 21 | 12 − 21 |
| --- | ---: | ---: | ---: | ---: | --- | ---: | ---: | ---: |
| G | 7,000 | 215 | 0 | 14,000 | 2 | 0.6 | 129 | 86 |
| H | 7,000 | 215 | 0 | 7,000 | 1 | 0.8 | 172 | 43 |
| I (corrected) | 7,000 | 215 | 1 | 7,000 | 1 | 1.0 | 215 | 0 |
| J | 40,000 | 1,228 | 0 | — | 2 | 0 | 0 | 1,228 |
| K | 55,000 | 1,689 | 0 | — | — | 0 | 0 | 1,689 |
| L | 96,000 | 2,947 | 0 | — | — | 0 | 0 | 2,947 |
| M | 7,000 | 215 | 0 | 7,000 | 1 | 0.8 | 172 | 43 |

Arithmetic: 7,000 × 0.0307 = 214.90 → 215. G: Columns B + C = 7,000 +
7,000 = 14,000; Table 2, no children, "does not exceed $14,000" → 60%;
215 × 0.6 = 129. H and M: Column A 7,000; Table 1, no children, $7,000 → 80%;
172. I: Column A 7,000 (the spouse's 20,000 is not in Column A); Table 1,
1 dependent child, $16,000 → 100%; 215. J: 40,000 × 0.0307 = 1,228; 40,000
exceeds Table 2's last column ($15,250) on the filer's income alone. K:
55,000 × 0.0307 = 1,688.50 → 1,689. L: 96,000 × 0.0307 = 2,947.20 → 2,947.

## Uncertainty both models raised

The PA Personal Income Tax Guide, Tax Forgiveness, lists "The claimant is
married but the claimant and the claimant's spouse file separate income tax
returns" among the situations in which a claimant "is considered single". The
2024 and 2025 Schedule SP and its instructions say the opposite for the form:
Columns B and C with Table 2 ("Married Claimants, even if filing
separately"; "There is no advantage to filing separately"). The figures above,
and the graph, follow the form and its instructions. Under the guide's
reading, G would be 80% (172, net 43) rather than 60%.
