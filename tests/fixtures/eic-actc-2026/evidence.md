# Wage-only EIC and additional child tax credit, 2026

An independent Claude subagent without repository access derived the examples from sources retrieved on 2026-12-25 UTC. Claude reran the derivation and separately checked the admitted household arithmetic. The fixture retains inputs, the published EIC amounts and independent whole-return derivations. Join cases.csv to branches.csv on id for the cited rows, child ages, stop reasons and evidence labels. Join controls.csv to control-sources.csv on id for the stipulated lines.

- **Independent derivation** applies to the household returns and to each synthetic arithmetic control.
- **Published table row** applies to the EIC cells. The graph emulates the printed table with a midpoint formula and two empirical edge rules in ScheduleEICCommon.tableEntry. The IRS does not state those rules. Both ends of each of the 1,413 transcribed intervals are checked for four statuses and four child counts, including rows spanning the maximum.

The 209 cases include 208 admitted households across all 14 status and child-count combinations. They cover wages where EIC has stopped but the additional child tax credit is still positive. With three children the Part II-B branch switches off at $33,900 for Single and $36,500 for joint, Head of Household and qualifying surviving spouse. At $95,000 for Single and Head of Household, [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) line 6 is $4,900. Line 7 is $1,274, below regular tax on line 10, so line 11 is zero.

The nine rows marked `v3` in branches.csv bracket three more Schedule 8812 line 16a stops by one cent. At $36,500 for Single with one child, $54,850 for Single with two and $54,200 for joint with one, the Tax Table steps across the available child credit. Line 16a falls to zero, later worksheet lines stay blank and Form 1040 line 28 is zero. The published Tax Table and EIC Table intervals appear in each row’s source note.

## References

Blank cells mean the form skipped a line. The one 99-cent request falls below the first table interval.

- [Publication 596](https://www.irs.gov/pub/irs-pdf/p596.pdf), rules 1–15 and chapter 4, including the $1 test on page 24. Both owners must independently meet the residency and identification requirements. Childless households require at least one filer aged 25–64. In the child variants the same one to three children qualify for both credits.
- [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf), Tax Table pages 2–13 and EIC Table pages 16–27. Use wages for both AGI and earned income. Read the printed column and starred cutoffs. Only joint uses the joint EIC column. The existing lookup has a separate exhaustive test against the transcription, including rows spanning the maximum. The $95,000 ceiling is a development scope choice.
- [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf), lines 1a–24a, 27a and 28. Subtract the basic standard deduction, floor at zero, look up tax, then subtract the nonrefundable credit up to tax. The two refundable amounts are separate outputs. Neither line 32b recapture nor a net refund is covered.
- [Schedule 8812](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf), pages 1–2. The supplied line 13 equals tax on line 18 since no other credits precede it. Line 14 takes the smaller of the available tax and $2,200 per child. Stop on zero unused credit. Otherwise cap the unused amount at $1,700 per child, and compare it with 15% of earned income over $2,500. The earned-income input equals combined box 1. At derivation the [draft 2026 Schedule 8812 instructions](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf) provided Credit Limit Worksheet A for line 13 and the earned-income definition for line 18a. Both amounts are supplied stipulations with guards. The [final edition check](../credit-order-2026/evidence.md) confirms both rules. EIC-dependent cells still rely on Form 1040 instructions. No draft worksheet values are fixture targets.

For three children when line 20 is below line 17, sum the stipulated W-2 boxes 4 and 6 for all earners. For the three-child variant, require equal boxes 1, 3 and 5 per earner. [Publication 15 (2026), pp. 1–2](https://www.irs.gov/pub/irs-prior/p15--2026.pdf) gives employee rates of 6.2% and 1.45% respectively. The $95,000 household ceiling keeps every earner under the $184,500 Social Security wage base. Admission requires the stipulated annual products rounded half up once to cents. This excludes payroll differences from per-paycheck rounding. Subtract EIC, floor at zero, take the larger of this result and line 20, then cap at line 17. The synthetic controls supply lines 16b, 17, 18a, 21, 22 and 24 to isolate both outcomes and a tie. Keep products unrounded. Absolute tolerance $0.00000001 covers binary64 conversion and arithmetic at these magnitudes and is smaller than the smallest credit step in the fixtures.

## Source SHA-256 digests

| 2026 source | SHA-256 |
| --- | --- |
| Publication 1040 | c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9 |
| Publication 596 | b849a1a05a4f99dc45923eb490a7ef70badc6f58024b9fb5be9f4ef68e52fa22 |
| Publication 15 | b46c3622439d8521e3a0faca4cd5b5ece3451b526f65f06a5e38d5c9f804c88b |
| Schedule 8812 | 05b96bd809b37cfd0c223ac0909d2d82645eb8bfd6244701189f40ab8a4ab45c |
| Draft Schedule 8812 instructions | d1b1893ee232e2cd909a94ac2ef3ba9f2bb2a9591f8f238a6c61b75db3bf4335 |
| Form 1040 | b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef |
| Form 6251 | e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c |
