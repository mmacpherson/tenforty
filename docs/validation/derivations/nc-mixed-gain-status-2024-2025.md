# North Carolina 2024/2025 mixed wages and gain: MFJ, HoH and QSS

Frozen independent derivation by Terra, 2026-11-30; no NC implementation, generated graph or engine output consulted. Official sources retrieved 2026-11-30 and archived as documented in `2026-11-30-nuc6-independent-deductions.md`. Earlier separate branch work included general code review; this derivation is source-only as to NC tax formulas, not a claim of complete repository blindness. Not a published worked example. These three statuses supplement, rather than replace, the prior Single source derivation; MFS is a separate supported-fact/eligibility question.

Both years, full-year NC resident, wages $100,000 and taxable ordinary long-term gain $30,015 from sale of personally owned stock; federal and NC adjusted income $130,015. No other income, adjustments, additions, subtractions, itemization, tax credits or special gain exclusions; choose federal and NC standard deductions. MFJ taxpayer/spouse under65, neither blind, no dependents. HoH one qualifying dependent child and taxpayer pays over half household costs. QSS spouse died in 2023, no remarriage, one qualifying dependent child and taxpayer pays over half household costs; child a full-time student age20 without income. No child under age17 qualifies for federal child tax credit: D-400 L10a/L10b zero in these scenarios even if an other-dependent credit is available federally. Tax shown is NC income tax before credits, not withholding/refund. Scenarios represent distinct taxpayers/statuses.

[2024 D-401](https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open) and [2025 D-401](https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open): p.13 L10 requires a child for whom federal child tax credit was allowed; p.14 Single status table gives MFJ/QSS standard $25,500 and HoH $19,125, with L14 full-year taxable income carried from adjusted income minus deductions. p.14 Instruction L15 gives 2024 rate 4.5% / 2025 rate 4.25%; p.4 rounds cents to nearest dollar, .50 and above up. IRS 1040 income lines establish wages plus taxable capital gain as AGI under no adjustment assumptions; no federal tax calculation is asserted.

| Year | Status | D-400 L10b child deduction | L11 standard | L14 taxable income | L15 raw rate computation | L15 whole-dollar entry |
|---|---|---:|---:|---:|---:|---:|
| 2024 | MFJ | 0 | 25,500 | 104,515 | 104,515×0.045 = 4,703.175 | 4,703 |
| 2024 | QSS | 0 | 25,500 | 104,515 | 104,515×0.045 = 4,703.175 | 4,703 |
| 2024 | HoH | 0 | 19,125 | 110,890 | 110,890×0.045 = 4,990.05 | 4,990 |
| 2025 | MFJ | 0 | 25,500 | 104,515 | 104,515×0.0425 = 4,441.8875 | 4,442 |
| 2025 | QSS | 0 | 25,500 | 104,515 | 104,515×0.0425 = 4,441.8875 | 4,442 |
| 2025 | HoH | 0 | 19,125 | 110,890 | 110,890×0.0425 = 4,712.825 | 4,713 |

Arithmetic: 130,015−25,500=104,515 and 130,015−19,125=110,890. None of these final amounts hits a half-dollar rounding tie. Source citations and calculations are fixed before implementation comparison; neither an output-derived tolerance nor backend snapshot is used. These are only regular long-term gain plus wages, not special gain categories, capital losses, business/self-employment, nonresident status, itemization, or universal state certification.
