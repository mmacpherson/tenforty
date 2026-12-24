# W-2 households with direct HSA contributions, Form 8889 Part I through Form 1040 line 24a · 2026-12-24 UTC

**Evidence kind: independent derivation.** Claude independently derived these values from the IRS PDFs listed below, read with `pdftotext`. No tenforty code, output, test fixture or generated graph was read, run or imported. The Tax Table was parsed from Publication 1040 itself rather than taken from the repo transcription.

The source notes below describe the independent derivation. The verification script and source PDFs remain outside this repository. The committed CSV omits the notes column. The implementation refuses G04, G05, G07, G11, G20, G21 and G25 pending Form 5329, and G16 pending final EIC instructions. Their arithmetic below documents the independent derivation only. For two HSAs with family coverage, A_L6 supplies the agreed primary allocation. Other line 6 amounts are computed. Box 5 equals box 1 for these cases.

`cases.csv` has 27 cases. G01–G16 are Single with one W-2. G17–G27 are joint returns with two W-2s. `A_`/`B_` columns hold each spouse's Form 8889 lines (`L1`–`L13`) and Form 5329 Part VII lines (`X47`–`X49`); they are blank where that person files no Form 8889. `S1_` columns are Schedule 1 lines, `S2_` columns are Schedule 2 lines and `AMT_` columns are Form 6251 lines. Unprefixed `L` columns are Form 1040 lines.

## Decisions and flags (read first)

1. **Over-limit contributions reach line 24a through Form 5329.** When line 2 exceeds line 12, the excess carries a 6% excise tax. The path is Form 5329 Part VII line 49, then Schedule 2 line 18, then Schedule 2 line 21, then Form 1040 line 23, which goes into line 24a. Leaving that tax out would make line 24a wrong. So the cases include it, using the final 2026 Form 5329, its instructions and Schedule 2. These sources go beyond the four forms named in the request. Affected cases: G04, G05, G07, G11, G20, G21 and G25.
2. **Facts these cases need as inputs, with no default:**
   - **HSA value on December 31, 2026**, including 2026 contributions made in 2027. Form 5329 line 49 takes 6% of the *smaller* of the excess and this value. G05 is the case where the value binds (excess 600, value 400, tax 24.00). The column is only meaningful when `X48` > 0.
   - **Excess not withdrawn by the due date.** Instr 5329 p.8, line 47, lets a timely withdrawal remove the excess from line 47. The withdrawal and its earnings would then go on Form 8889 lines 14a/14b and in income, which is outside this scope.
   - **No 2025 excess**, so Form 5329 line 42 is zero and lines 43–46 are zero.
   - **The line 6 allocation between spouses who both have HSAs with family coverage.** Instr 8889 p.7 says to "divide the amount on line 5 equally ... unless you both agree on a different allocation". Equal division is the printed rule absent agreement. G23 is the agreed-split case (6,000 / 2,750).
3. **Excess *employer* contributions are excluded.** In those cases code W exceeds line 8. Instr 8889 p.8 says the excess is "Other income" only "if the excess was not included in income on Form W-2", and the form does not settle that fact. `derive.py` asserts the excess is zero. G11 and G21 use code W *exactly equal* to the limit, so line 12 and line 13 are zero.
4. **Both spouses with their own Forms 8889 are well-defined from final sources and are included (G22–G26).** These final sources settle them:
   - Form 8889 Part I header: "complete a separate Part I for each spouse".
   - Instr p.4: "Complete a separate Form 8889 for each spouse. Combine the amounts on line 13 of both Forms 8889 and enter this amount on Schedule 1 (Form 1040), line 13". The same page says "if you and your spouse are both eligible individuals and either of you has an HDHP with family coverage, you both are treated as having only the family coverage plan. Disregard any plans with self-only coverage."
   - Instr p.7: line 6 split for family coverage, and line 7 = 1,000 for a married owner aged 55+ with family coverage all year.
   - Instr 5329 p.2: "complete a separate form for each of you. Include the combined tax on Schedule 2 (Form 1040), ... line 18".
   - **G26** (A has family coverage, B self-only, both have HSAs) relies on the "treated as family" rule. Both forms check the family box and use 8,750 on line 3.
5. **G16 and the earned income credit.** In G16 the HSA deduction takes AGI to 15,140, below the 19,540 no-children cutoff. Earned income (wages) is still 19,540. Publication 1040's EIC table footnote says "$19,540 or more ... you can't take the credit" for the amount looked up. How AGI and earned income combine is set by the EIC worksheet in the Form 1040 instructions, which are **draft** for 2026, so the derivation omits it. Here, the credit being zero is an assumed fact.
6. **Single with family coverage (G06, G07, G09)** is taken as an input, for example a plan that covers a non-dependent. Line 3 and the line 3 chart treat "unmarried" family coverage explicitly (chart: 9,750 for unmarried 55+).

## Assumptions (every case)

- Wage-only household: one W-2 (Single) or one per spouse (joint), box 5 = box 1, standard deduction, no dependents, under 65 and not blind, not claimable as a dependent, ordinary Tax Table / worksheet route.
- No other income, adjustments, credits or taxes. Box 1 is already net of any code W cafeteria amounts and is not adjusted.
- HSA owners are eligible individuals on the first day of **all 12 months** with the same coverage. They are not enrolled in Medicare and are not someone's dependent. There is no last-month rule, no Archer MSA (line 4 = 0), no QHFD (line 10 = 0), no distributions (Part II all zero) and no Part III.
- Code W is entirely for 2026 and was paid in 2026, so the Employer Contribution Worksheet gives line 9 = code W.
- In joint cases with one owner, the other spouse has no HSA. When the owner has self-only coverage, the other spouse has no HDHP family coverage, so line 3 rule 1 does not switch the owner to the family amount.
- "55+" means age 55 or older at the end of 2026.

## Rules as printed

| Line | Rule | Source |
|---|---|---|
| 8889 L3 | under 55, all year: 4,400 self-only / 8,750 family | Form 8889 (2026) line 3; Instr p.4 "Figuring Your HSA Deduction" and line 3 item 3 |
| 8889 L3, 55+ | +1,000 if unmarried, or married with self-only coverage all year (5,400; 9,750 unmarried family) | Instr p.4 Note "additional contribution of $1,000"; p.5 line 3 item 6; p.6 chart ("$5,400", "$9,750") |
| 8889 L5 | L3 − L4, floored at 0 | Form |
| 8889 L6 | = L5; if spouses each have HSAs and family coverage, the allocated share of L5 (equal unless agreed) | Form; Instr p.7 "Line 6" |
| 8889 L7 | 55+, married, family: 1,000 when all 12 months qualify | Form; Instr p.7 "Line 7" Tip; Instr p.5 item 6 Note |
| 8889 L8, L11, L12 | L6 + L7; L9 + L10; L8 − L11 floored at 0 | Form |
| 8889 L9 | employer contributions, W-2 box 12 code W | Form; Instr p.7 "Line 9" |
| 8889 L13 | "Generally, enter the smaller of line 2 or line 12 on line 13 and on Schedule 1 (Form 1040), Part II, line 13" | Instr p.8 |
| Sch 1 L13, L26 | sum of both spouses' L13 (Instr p.4); L26 = L13 (no other adjustments), to 1040 L10 | Schedule 1 (2026) lines 13, 26 |
| 1040 L9–L15 | L9 = wages; L11a = L9 − L10; L11b = L11a; L12e = 16,100 / 32,200; L15 = L11b − L14 floored at 0 | Form 1040 (2026) p.1–2 |
| 1040 L16 | Tax Table (L15 < 100,000), printed row "at least ... but less than", whole dollars; else Tax Computation Worksheet A (Single: ≤105,700 × 22% − 5,288.00; ≤201,775 × 24% − 7,402.00) or B (joint: ≤100,800 × 12% − 496.00; ≤211,400 × 22% − 10,576.00), exact cents | Publication 1040 (2026) pp.2–13, p.14 |
| 6251 | L1a = 1040 L14; L1b = L11b − L1a; L2a = L12e; L4 = AGI; L5 = 90,100 / 140,200; L6 floored at 0; L7 = 26% × L6; L10 = 1040 L16; L11 = L9 − L10 floored at 0 | Form 6251 (2026). **L11 = 0 in every case** (asserted); largest L7 is 26,299 (G15) against regular tax 34,634 |
| 5329 L47–L49 | L47 = L2 − L12 if positive (Instr 5329 p.8); L48 = L47; L49 = 6% × min(L48, HSA value 12/31/2026) | Form 5329 (2026) Part VII |
| Sch 2 | L18 = combined 5329 L49; L21 = L18 here | Schedule 2 (2026) lines 18, 20, 21 |
| 1040 L17–L24a | L17 = Sch 2 L3 = AMT = 0; L18 = L16; L19–L21 = 0; L22 = L18; L23 = Sch 2 L21; L24a = L22 + L23 | Form 1040 (2026) p.2 |

**Rounding.** The forms print no rounding step for these lines. The following are exact and unrounded:

- every Form 8889 line
- the worksheet tax (to the cent, e.g. G22 13,717.50)
- Form 5329 line 49 (G04: 6% × 1 = 0.06)

The script refuses any sub-cent line 49, and every excess is chosen so that line 49 comes out in whole cents. The Tax Table is read as printed, and line 15 with cents (G03: 29,500.01) is looked up as it stands. No whole-dollar rounding option was applied, because that option lives in the Form 1040 instructions, which are draft.

**Tax Table handling.** `derive.py` parses all 2,062 printed rows (0 to 100,000) from Publication 1040 pp.2–13 and checks them two ways:

- The rows are contiguous from 0 to 100,000.
- With `--verify`, each Single and joint row from 25 up equals the tax at the row midpoint, rounded half up to whole dollars. The tax is computed from the Rev. Proc. 2025-32 §4.01 Tables 1 and 3 rate schedules. All 2,062 rows match.

Every case also asserts that its own row equals the midpoint tax. The first two rows (0–5 → 0, 5–15 → 1) are printed vertically split and were read by eye.

## Cases at a glance

- **Single, self-only, wages 50,000 (G01–G05):** contribution below the limit, at it, one cent below, one dollar above (Form 5329 0.06), and 600 above with the HSA value capping line 49 at 24.00.
- **Family coverage (G06, G07):** at the limit, and above it.
- **55+ (G08, G09):** self-only 5,400; unmarried family 9,750.
- **Employer contributions (G10, G11):** code W 1,500 with own contributions filling line 12 exactly; code W 4,400 exhausting the limit, so line 13 is 0.
- **Taxable-income edges (G12–G14):**
  - G12 lands on the 50,400 bracket-edge row.
  - G13: the deduction moves taxable income from the worksheet (103,900) to the Tax Table (99,500).
  - G14: taxable income of exactly 105,700 takes the inclusive worksheet row, giving 17,966.00, which equals the Rev. Proc. Table 3 figure at 105,700.
- **Wage-range ends (G15, G16):** G15 is the top of the Single range, worksheet 24%. G16 is the bottom: taxable income floors at 0 (see flag 5).
- **Joint, one owner (G17–G21, G27):** self-only; family on worksheet Section B; 55+ family with line 7 = 1,000; employer plus own contributions over line 12 (Form 5329 15.00); employer exhausting the limit (60.00); G27 moves from worksheet (107,800) to Tax Table (99,050).
- **Joint, both spouses own HSAs (G22–G26):** equal split; agreed split; both 55+ (4,375 + 1,000 each); both self-only, with B over the limit and Form 5329 on B's form (36.00); mixed coverage treated as family.

## Hand checks

Claude worked 17 cases (`HAND` in `derive.py`) by hand: G01, G04, G05, G07, G09, G11, G13, G14, G15, G16, G18, G19, G21, G22, G24, G25 and G27. Each covers Schedule 1 line 13, Form 1040 lines 15, 16, 23 and 24a.

- Claude computed Tax Table values at the row midpoint from the Rev. Proc. rates, then confirmed them against the printed rows by grepping the PDF text separately from the parser: rows 29,500; 30,900; 34,150; 43,900; 60,150; 99,500 (Single), and 69,000; 78,050; 87,800; 99,050 (joint).
- Claude computed worksheet values by hand.

**All 17 agreed with the script on the first run. There were no disagreements to resolve.** Claude altered one hand value (G22 line 16 to 13,717) in a scratch copy, and `--verify` failed on it.

`--verify` also searches the text extractions for each constant and rule string the script uses (28 strings: limits, catch-up, line 6 split, line 13 rule, standard deductions, worksheet rows, 5329 rate and line 47 rule, 6251 exemptions and 26% rule, and the "Created" footers).

## Sources (retrieved 2026-12-24 ~06:04–06:06 UTC)

| Document | Edition check | URL | SHA-256 |
|---|---|---|---|
| Form 8889 (2026) | "Form 8889 (2026) Created 4/30/26", final | https://www.irs.gov/pub/irs-pdf/f8889.pdf | e206d84f0ce3b2a4add7a97e5de8f873b11bd0a16e34e7cd98f9c4dcc87a178d |
| Instructions for Form 8889 (2026) | "2026 Instructions for Form 8889", no draft marking | https://www.irs.gov/pub/irs-pdf/i8889.pdf | 198d8e1bd14219db52bd96559f1a62806d3213cd3ef9e9ce503365404373f83c |
| Form 1040 (2026) | "Created 11/17/26", final | https://www.irs.gov/pub/irs-pdf/f1040.pdf | b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef |
| Schedule 1 (Form 1040) 2026 | "Created 4/24/26", final | https://www.irs.gov/pub/irs-pdf/f1040s1.pdf | 975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7 |
| Schedule 2 (Form 1040) 2026 | "Created 4/27/26", final | https://www.irs.gov/pub/irs-pdf/f1040s2.pdf | f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88 |
| Publication 1040 (2026), Tax Table and Tax Computation Worksheet | cover "Aug 28, 2026", final, no draft marking | https://www.irs.gov/pub/irs-pdf/p1040.pdf | c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9 |
| Form 6251 (2026) | "Created 5/26/26", final | https://www.irs.gov/pub/irs-pdf/f6251.pdf | e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c |
| Form 5329 (2026) | "Created 11/12/26", final | https://www.irs.gov/pub/irs-pdf/f5329.pdf | ebc438f7a940285815d43980a59c6cd5fed3ac76c4aab0e85ce0895df53fca2e |
| Instructions for Form 5329 (2026) | dated "Dec 2, 2026", no draft marking | https://www.irs.gov/pub/irs-pdf/i5329.pdf | 09905a3e2255c90cfc16f9b216d4e9041c6ced48a610dfac5031cd23813bd3e9 |
| Rev. Proc. 2025-32 (rate tables, midpoint cross-check only) | — | https://www.irs.gov/pub/irs-drop/rp-25-32.pdf | e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b |
| Form 8959 (2026) (downloaded; not needed, box 5 ≤ thresholds) | "Created 5/27/26", final | https://www.irs.gov/pub/irs-pdf/f8959.pdf | ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe |

The hashes for Form 8889, its instructions, Form 1040, Publication 1040, Form 6251, Form 8959 and Rev. Proc. 2025-32 match those recorded in the earlier `aqx-*` sets. The Form 1040 instructions for 2026 were not used, because they are draft.
