# MD/ME 2024–2025: all supported statuses, regular long-term gain plus wages

Independent derivation, Terra, frozen 2026-11-30 before any state implementation/engine comparison. Earlier unrelated shared branch review and prior state-fixture inventory were seen; these particular arithmetic results were derived from official forms and simple integer/rational arithmetic only. Evidence is independent derivation, not published worked examples. This supplements the previous Single-only freeze and does not change it. The state output is income tax **before** credits and excludes Maryland local income tax, which may actually apply.

## Common inputs and legal assumptions

Each scenario is a full-year resident of the relevant state, with wages $100,000 plus regular long-term gain $30,015 from sale of personally held stock, federal AGI $130,015, no adjustments, carryover losses, other income, state additions/subtractions, credits included in the reported line, special gain classifications or nonresident periods. Force federal and state standard deduction; taxpayer not blind, under 65, not a dependent and eligible for standard deduction. Single has no spouse/dependents. MFS has spouse earning income, separately files, spouse does not itemize and taxpayer cannot claim a spouse exemption. MFJ has spouse under 65, not blind, no dependents. HoH has one qualifying dependent child. QSS has one qualifying dependent child, paid over half household cost, spouse died 2023, and taxpayer did not remarry; child is a full-time student aged 20, has no income and qualifies as dependent in both 2024/25. HoH/QSS assumptions meet the federal status rules, and yield two Maryland exemptions but one Maine personal exemption; any dependent credit is intentionally not included in the state-tax-before-credits line. These are status-specific scenarios, not one taxpayer claiming contradictory statuses at once. 2025 Maryland AGI below $350,000: no additional net capital-gain surtax. Federal tax computation not asserted.

The deliberately chosen AGI gives Maine Single/MFS phaseout ratios exactly 0.4382 in 2024 and 0.4002 in 2025, avoiding four-decimal ambiguity. All Maryland state-tax expressions avoid exact half-cent. Maine filed amounts are whole dollars; Maryland instructions permit choosing whole-dollar entries (50 cents upward), after nearest-cent state calculations. For simplicity both state-tax columns below use that optional whole-dollar presentation; exact raw values are shown to support audit, not as separately rounded monetary returns.

## Maryland

[2024 resident booklet](https://www.marylandcomptroller.gov/content/dam/mdcomp/tax/instructions/2024/Resident-Booklet.pdf): PDF p.12 Chart 10A Single/MFS exemption $800 at AGI over $125,000–$150,000; Joint/HoH/QSS $3,200 each at AGI ≤$150,000; PDF p.20 Instruction 16 worksheet standard $2,700 Single/MFS, $5,450 Joint/HoH/QSS at this income; PDF pp.22 and 40 Instruction 17/17A rates, Single/MFS $5,947.50 + 5.25% over $125,000, Joint/HoH/QSS $90 + 4.75% over $3,000 for selected interval. [2025 resident booklet](https://www.marylandcomptroller.gov/content/dam/mdcomp/tax/instructions/2025/resident-booklet.pdf): PDF p.12 Chart 10A same exemption bands; PDF p.21 flat standard $3,350 Single/MFS or $6,700 Joint/HoH/QSS; PDF pp.22 and 41 corresponding selected 17A schedules. PDF p.9 of each permits whole-dollar rounding and specifies state calculation to nearest cent. All individual year/status input amounts above provide two qualified exemptions for Joint/HoH/QSS.

| Year | Status | L16 AGI | L17 standard | L19 exemptions | L20 taxable | L21 exact schedule before rounding | L21 whole-dollar entry |
|---|---|---:|---:|---:|---:|---:|---:|
| 2024 | Single | 130,015 | 2,700 | 800 | 126,515 | 6,027.0375 | 6,027 |
| 2024 | MFS | 130,015 | 2,700 | 800 | 126,515 | 6,027.0375 | 6,027 |
| 2024 | MFJ | 130,015 | 5,450 | 6,400 | 118,165 | 5,560.3375 | 5,560 |
| 2024 | HoH | 130,015 | 5,450 | 6,400 | 118,165 | 5,560.3375 | 5,560 |
| 2024 | QSS | 130,015 | 5,450 | 6,400 | 118,165 | 5,560.3375 | 5,560 |
| 2025 | Single | 130,015 | 3,350 | 800 | 125,865 | 5,992.9125 | 5,993 |
| 2025 | MFS | 130,015 | 3,350 | 800 | 125,865 | 5,992.9125 | 5,993 |
| 2025 | MFJ | 130,015 | 6,700 | 6,400 | 116,915 | 5,500.9625 | 5,501 |
| 2025 | HoH | 130,015 | 6,700 | 6,400 | 116,915 | 5,500.9625 | 5,501 |
| 2025 | QSS | 130,015 | 6,700 | 6,400 | 116,915 | 5,500.9625 | 5,501 |

Examples: 2024 Single 5,947.50+(126,515−125,000)×0.0525=6,027.0375; 2025 Joint 90+(116,915−3,000)×0.0475=5,500.9625. None is an exact half-cent; nearest-cent followed by optional whole-dollar rounding agrees with the displayed whole-dollar result. Do not use these amounts as total state-plus-local tax or as unrounded-engine snapshots.

## Maine

[2024 1040ME instructions](https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_book_gen_instr.pdf) p.4: Single/MFS deduction phaseout starts $97,150, denominator $75,000; HoH $145,750, MFJ/QSS $194,300, so only Single/MFS phase out at this income; standard Single/MFS $14,600, HoH $21,900, MFJ/QSS $29,200; personal exemption $5,000 per eligible adult. [2024 rate schedule](https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/ind_tax_rate_sched_2024.pdf) p.1: Single/MFS ≥61,600: 3,911+7.15% excess; HoH ≥92,450: 5,870+7.15% excess; Joint/QSS $52,100–$123,250: 3,022+6.75% excess. [2025 1040ME instructions](https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_gen_instr_w_cover_pg.pdf) pp.4 and 12: Single/MFS phaseout starts $100,000 / denominator $75,000; HoH $150,000, MFJ/QSS $200,050; standards $15,000 / $22,500 / $30,000 respectively, $5,150 exemption per eligible adult. 2025 schedule Single/MFS ≥63,450: 4,028+7.15% excess; HoH ≥95,150: 6,041+7.15% excess; Joint/QSS $53,600–$126,900: 3,109+6.75% excess. Form 1040ME L19 subtracts L17 and L18 from L16. Maine requires whole-dollar entries, 50 cents up. Use published rate-schedule base amounts rather than recalculating them from earlier brackets.

2024 Single/MFS: (130,015−97,150)/75,000 = 0.4382, 14,600×0.4382=6,397.72, rounded worksheet amount 6,398 and L17=8,202. 2025: (130,015−100,000)/75,000=0.4002; 15,000×0.4002=6,003 and L17=8,997. Other statuses below their phaseout thresholds.

| Year | Status | L17 deduction | L18 exemption | L19 taxable | L20 exact published schedule | L20 whole-dollar |
|---|---|---:|---:|---:|---:|---:|
| 2024 | Single | 8,202 | 5,000 | 116,813 | 7,858.7295 | 7,859 |
| 2024 | MFS | 8,202 | 5,000 | 116,813 | 7,858.7295 | 7,859 |
| 2024 | MFJ | 29,200 | 10,000 | 90,815 | 5,635.2625 | 5,635 |
| 2024 | HoH | 21,900 | 5,000 | 103,115 | 6,632.5475 | 6,633 |
| 2024 | QSS | 29,200 | 5,000 | 95,815 | 5,972.7625 | 5,973 |
| 2025 | Single | 8,997 | 5,150 | 115,868 | 7,775.887 | 7,776 |
| 2025 | MFS | 8,997 | 5,150 | 115,868 | 7,775.887 | 7,776 |
| 2025 | MFJ | 30,000 | 10,300 | 89,715 | 5,546.7625 | 5,547 |
| 2025 | HoH | 22,500 | 5,150 | 102,365 | 6,556.8725 | 6,557 |
| 2025 | QSS | 30,000 | 5,150 | 94,865 | 5,894.3875 | 5,894 |

Examples: 2024 Single 3,911+(116,813−61,600)×0.0715=7,858.7295; 2025 HoH 6,041+(102,365−95,150)×0.0715=6,556.8725. No selected result lies at a half-dollar tax tie.

## Coverage and provenance

This matrix independently covers all five supported statuses for the declared **wages + regular long-term gain** family, each year, under the stated standard-deduction assumptions. It does not establish admission for short-term gains, net capital losses, collectible/28% gains, special capital-gain exclusions, pass-through or business income, itemization or nonresident regimes. Those need separate evidence or explicit capability exclusions. It does not establish credits, local tax, full federal return, payment, refund or special cases outside these assumptions.

PDF source archive and SHA256 are in `2026-11-30-nuc6-md-me-mixed-gain.md`; those official sources were retrieved 2026-11-30. Federal tax-status assumptions are standard IRS qualifying-status rules; no asserted tax outcome depends on the federal preferential tax rate. No engine results were viewed or compared when fixing this packet.
