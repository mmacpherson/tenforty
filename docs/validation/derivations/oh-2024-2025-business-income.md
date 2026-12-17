# Ohio Business Income Deduction, 2024 and 2025

Evidence kind: **Independent derivation**. DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash, separately, from the official documents listed below, with no repository or software output, 2026-12-16; adjudicated by Claude Fable 5.2. Figures and notes are DeepSeek's. B3 to B5 rest on that one derivation plus the adjudicator's recomputation.

## Scenarios

Full-year Ohio residents under 65, no dependents, W-2 wages plus one Schedule C owned by the filer. B1 Single 30,000 wages, 20,000 profit; B2 MFS 30,000, 20,000; B3 Single 30,000, 300,000; B4 MFS 30,000, 300,000; B5 MFJ 30,000, 300,000; B6 Single 0, 250,000; B7 Single 60,000, -10,000; B8 Single 0, 40,000.

## Figures

| Case | Year | federal_agi | half_se_tax | total_business_income | business_income_deduction | taxable_business_income | ohio_agi | exemption_amount | income_tax_base | line_6 | line_7 | line_8a | line_8b | line_8c | line_9 | line_10 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| B1 | 2024 | 48587 | 1413 | 20000 | 20000 | 0 | 28587 | 2150 | 26437 | 0 | 26437 | 371 | 0 | 371 | 0 | 371 |
| B1 | 2025 | 48587 | 1413 | 20000 | 20000 | 0 | 28587 | 2150 | 26437 | 0 | 26437 | 353 | 0 | 353 | 0 | 353 |
| B2 | 2024 | 48587 | 1413 | 20000 | 20000 | 0 | 28587 | 2150 | 26437 | 0 | 26437 | 371 | 0 | 371 | 0 | 371 |
| B2 | 2025 | 48587 | 1413 | 20000 | 20000 | 0 | 28587 | 2150 | 26437 | 0 | 26437 | 353 | 0 | 353 | 0 | 353 |
| B3 | 2024 | 317390 | 12610 | 300000 | 250000 | 50000 | 67390 | 1900 | 65490 | 50000 | 15490 | 0 | 1500 | 1500 | 0 | 1500 |
| B3 | 2025 | 316925 | 13075 | 300000 | 250000 | 50000 | 66925 | 1900 | 65025 | 50000 | 15025 | 0 | 1500 | 1500 | 0 | 1500 |
| B4 | 2024 | 317390 | 12610 | 300000 | 125000 | 175000 | 192390 | 1900 | 190490 | 175000 | 15490 | 0 | 5250 | 5250 | 0 | 5250 |
| B4 | 2025 | 316925 | 13075 | 300000 | 125000 | 175000 | 191925 | 1900 | 190025 | 175000 | 15025 | 0 | 5250 | 5250 | 0 | 5250 |
| B5 | 2024 | 317390 | 12610 | 300000 | 250000 | 50000 | 67390 | 3800 | 63590 | 50000 | 13590 | 0 | 1500 | 1500 | 0 | 1500 |
| B5 | 2025 | 316925 | 13075 | 300000 | 250000 | 50000 | 66925 | 3800 | 63125 | 50000 | 13125 | 0 | 1500 | 1500 | 0 | 1500 |
| B6 | 2024 | 236199 | 13801 | 250000 | 236199 | 0 | 0 | 1900 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| B6 | 2025 | 235734 | 14266 | 250000 | 235734 | 0 | 0 | 1900 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| B7 | 2024 | 50000 | 0 | -10000 | 0 | 0 | 50000 | 2150 | 47850 | 0 | 47850 | 960 | 0 | 960 | 0 | 960 |
| B7 | 2025 | 50000 | 0 | -10000 | 0 | 0 | 50000 | 2150 | 47850 | 0 | 47850 | 942 | 0 | 942 | 0 | 942 |
| B8 | 2024 | 37174 | 2826 | 40000 | 37174 | 0 | 0 | 2400 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| B8 | 2025 | 37174 | 2826 | 40000 | 37174 | 0 | 0 | 2400 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |

## Review

### Ohio business income deduction: adjudication of two blind derivations (2026-12-16)

Derivers: DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash, separately, from sources/INDEX.md only. Adjudicator: Claude
Fable 5.2, from the same documents. No tenforty output was used.

- B1, B2, B6, B7, B8, both years: the derivers agree on every line. Use either.
- B3, B4, B5, both years: use DeepSeek. GLM's half of the self-employment tax (14,470 / 14,935) ignores the 30,000 of
  W-2 wages that Schedule SE line 8a subtracts from the Social Security maximum. Recomputed: 2024,
  138,600 x 12.4% + 277,050 x 2.9% = 25,220.85, half 12,610; 2025, 146,100 x 12.4% + 8,034.45 = 26,150.85, half 13,075.
  The slip changes AGI and taxable lines by 1,860 but not line 10, which both give as 1,500 / 5,250 / 1,500.
  B3 to B5 therefore rest on one derivation plus this recomputation.

## Sources

| file | url | sha256 |
|---|---|---|
| 36700182-section-5747.02.html | https://codes.ohio.gov/ohio-revised-code/section-5747.02 | 36700182663f28bc5797ac4ff2db7b15d203b18f826e81be5f970f7d987b208f |
| 123ef745-1040-bundle-original-fi.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/1040-bundle-original-fi.pdf | 123ef74533bb449f6ffdd050ebbbd0ec86ddc52940e69cc911f1f6f819f371af |
| e87bcf67-it1040-booklet.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/it1040-booklet.pdf | e87bcf677747e7b304218f1d107b8d54389acb00851727bd0d8e487d80e0f9fb |
| 4e6432e2-1040-bundle-original-fi.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/1040-bundle-original-fi.pdf | 4e6432e23df3bf181a8e9d7ee5d5bb7e2e96a6a21dd65fa39c625fb8a7e2f57c |
| 931b21e7-it1040-booklet.pdf | https://dam.assets.ohio.gov/image/upload/v1767095693/tax.ohio.gov/forms/ohio_individual/individual/2025/it1040-booklet.pdf | 931b21e7484ba96e561cf2346d8a7d2a8005bd990724b5903c9a90acede5f50e |
| 08f6d73d-scheduleofcredits.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/scheduleofcredits.pdf | 08f6d73dec07264ffb827c5b0b11d6a4a090bee9989c2b957f3f2a78c60338de |
| 0a7a5435-f1040--2024.pdf | https://www.irs.gov/pub/irs-prior/f1040--2024.pdf | 0a7a54354283044cb41373c6faabfa50955d44bdf91b4b76fa1ca2bf13f6d718 |
| 2fe9bc20-f1040s1--2024.pdf | https://www.irs.gov/pub/irs-prior/f1040s1--2024.pdf | 2fe9bc204a82a037a50b21c6eda9949e266eafa423e604f312bc177fc721b552 |
| ac8ba97e-f1040sse--2024.pdf | https://www.irs.gov/pub/irs-prior/f1040sse--2024.pdf | ac8ba97e554b67275d0e888d709e0ecadc9b45634c52cd934fa9bdcfd15179b0 |
| 931b21e7-it1040-booklet.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/it1040-booklet.pdf | 931b21e7484ba96e561cf2346d8a7d2a8005bd990724b5903c9a90acede5f50e |
| e498ebdd-scheduleofcredits.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/scheduleofcredits.pdf | e498ebdd18547bd3b27c21f40bd33101babcf4d7b05ccc1fb876b57c09d862a7 |
| 3d31c226-f1040--2025.pdf | https://www.irs.gov/pub/irs-prior/f1040--2025.pdf | 3d31c226df0d189ced80e039d01cf0f8820c1019681a0f0ca6264de277b7e982 |
| 8dafec71-f1040s1--2025.pdf | https://www.irs.gov/pub/irs-prior/f1040s1--2025.pdf | 8dafec719f6a4716c259a2bdaca546d9bb9e262d1eabef885fe116a7327458fa |
| 05bc2b3e-f1040sse--2025.pdf | https://www.irs.gov/pub/irs-prior/f1040sse--2025.pdf | 05bc2b3e1dfca65d8c6fc6d652af4fa3736e953c6575d6e9f82590484677d347 |

## Deriver notes

### Ohio individual income tax — 2024 and 2025 blind derivation notes

#### Scope and sources

All amounts below come from the documents in `/sources` listed in `INDEX.md`. The case facts supply only W-2 wages and one Schedule C sole-proprietorship net profit or loss; there are no dependents, no other income, no other federal adjustments except the half self-employment-tax deduction, no Ohio additions or deductions other than the business-income deduction, no school-district tax, and no credits required by the facts. On the joint return the spouse has no income, so no joint filing credit is claimed.

The federal forms supplied do not include instructions, so the federal computation uses the lines and rates printed on the forms. The Ohio booklet and forms do include the relevant Ohio rules and rounding instructions.

---

#### Federal starting point: AGI and half self-employment tax

##### Federal AGI

**2024:** Form 1040 (2024), p. 1, line 11: “Subtract line 10 from line 9. This is your adjusted gross income.”
**2025:** Form 1040 (2025), p. 1, line 11a: “Subtract line 10 from line 9. This is your adjusted gross income.”

The components used here are:

- Form 1040 line 9 total income includes W-2 wages (line 1a/1z) and the Schedule C amount passed through Schedule 1.
- Schedule 1 (Form 1040) 2024, p. 1, line 3: “Business income or (loss). Attach Schedule C.”
- Schedule 1 (Form 1040) 2024, p. 2, line 15: “Deductible part of self-employment tax. Attach Schedule SE.”
- The 2025 Schedule 1 has the same line 3 on p. 1 and line 15 on p. 2: “Business income or (loss). Attach Schedule C” and “Deductible part of self-employment tax. Attach Schedule SE.”

Thus, for every case:

`federal AGI = W-2 wages + Schedule C net profit/loss − half self-employment tax`

##### Self-employment tax and its deductible half

**2024 Schedule SE** (`ac8ba97e-f1040sse--2024.pdf`, p. 1):

- Line 4a: “If line 3 is more than zero, multiply line 3 by 92.35% (0.9235). Otherwise, enter amount from line 3.”
- Line 7: “Maximum amount of combined wages and self-employment earnings subject to social security tax … for 2024 . . . 168,600.”
- Line 10: “Multiply the smaller of line 6 or line 9 by 12.4% (0.124).”
- Line 11: “Multiply line 6 by 2.9% (0.029).”
- Line 12: “Self-employment tax. Add lines 10 and 11.”
- Line 13: “Deduction for one-half of self-employment tax. Multiply line 12 by 50% (0.50). Enter here and on Schedule 1 (Form 1040), line 15.”

**2025 Schedule SE** (`05bc2b3e-f1040sse--2025.pdf`, p. 1):

- Line 4a: same 92.35% rule.
- Line 7: “Maximum amount of combined wages and self-employment earnings subject to social security tax … for 2025 . . . $176,100.”
- Lines 10–13: same 12.4%, 2.9%, add, and 50% rules as 2024.

For a loss, Schedule SE 2024/2025 line 4c says: “Combine lines 4a and 4b. If less than $400, stop; you don’t owe self-employment tax.” Therefore B7’s −$10,000 Schedule C loss produces no self-employment tax and no half-SE deduction.

The calculations in `submission.json` show each case’s line 4a, line 10, line 11, line 12 and line 13 arithmetic. The W-2 wages are treated as Social Security wages on Schedule SE line 8a, because the facts give W-2 wages and no other wage character; see the uncertainty note below.

---

#### 1. Is the business-income total reduced by the deductible part of self-employment tax?

**No.** The Schedule of Business Income starts from the Schedule C net profit or loss, not from a half-SE-adjusted amount.

**2024** (`123ef745-1040-bundle-original-fi.pdf`, p. 5; booklet `e87bcf67-it1040-booklet.pdf`, pp. 26–27):

- Schedule of Business Income, line 2: “Enter net profit or loss from a business reported on federal Schedule C. If you have multiple businesses, you must net business losses against business gains.”
- Line 10: “Total business income (add lines 1 through 9).”

**2025** (`4e6432e2-1040-bundle-original-fi.pdf`, p. 5; booklet `931b21e7-it1040-booklet.pdf`, pp. 26–27): the same line 2 and line 10 wording.

There is no line on the Schedule of Business Income for the federal half-SE deduction, and line 2 is expressly “net profit or loss … reported on federal Schedule C.” Therefore line 10 (the business-income total) is **not** reduced by the half-SE deduction.

The half-SE deduction can, however, indirectly limit the **deduction** because Part 2 line 11 says:

> “Enter the lesser of line 10 above or Ohio IT 1040, line 1. If negative, enter zero; stop here and do not complete Part 3.”

Ohio IT 1040 line 1 is federal AGI, which is already after the half-SE deduction. In B6 and B8, federal AGI is smaller than the Schedule C profit, so line 11—and therefore the business-income deduction on line 13—is capped at that smaller federal AGI even though the line 10 total remains the full Schedule C profit. In B1, B2, B3, B4, B5 and B7, federal AGI is not the binding cap.

**Conclusion:** `total_business_income` (Schedule of Business Income line 10) is not reduced by half-SE; `business_income_deduction` (line 13) can be reduced indirectly through the line 11 cap equal to federal AGI.

---

#### 2. Business-income deduction limits by filing status

**2024** (`123ef745-1040-bundle-original-fi.pdf`, p. 5, line 12):

> “Enter $250,000 if filing status is single or married filing jointly; OR Enter $125,000 if filing status is married filing separately.”

**2025** (`4e6432e2-1040-bundle-original-fi.pdf`, p. 5, line 12): identical wording.

Both booklets also state, on p. 11:

> “Taxpayers can deduct the first $250,000 ($125,000 for married separate filers) of their business income included in their federal adjusted gross income.”

So:

- Single: $250,000 cap.
- Married filing jointly: $250,000 cap.
- Married filing separately: $125,000 cap.
- The deduction is also capped by line 11 (lesser of line 10 or federal AGI). See rule 1 above.

The caps are the same in 2024 and 2025. B3 and B5 therefore use $250,000; B4 uses $125,000; B1, B2, B6, B7 and B8 are below the cap.

---

#### 3. Taxable business income when the Ohio income tax base is smaller; tax rate

**2024** (`123ef745-1040-bundle-original-fi.pdf`, p. 5):

- Line 14: “Line 11 minus line 13.”
- Line 15: “Taxable business income (enter the lesser of line 14 above or Ohio IT 1040, line 5). Enter here and on Ohio IT 1040, line 6.”
- Line 16: “Business income tax liability – multiply line 15 by 3% (.03). Enter here and on Ohio IT 1040, line 8b.”
- Part 3 note: “Note: If Ohio IT 1040, line 5 is zero, do not complete Part 3.”

**2025** (`4e6432e2-1040-bundle-original-fi.pdf`, p. 5): the same lines 14, 15 and 16, and the same Part 3 note.

The booklet states the rate for both years, p. 27:

> “Ohio taxes business income at a flat 3% rate. See R.C. 5747.02(A)(4).”

R.C. 5747.02(A)(4)(a) (`36700182-section-5747.02.html`) likewise provides that the tax “on taxable business income shall equal three per cent of the result obtained by subtracting any amount allowed under division (A)(4)(b) … from the individual’s taxable business income.”

R.C. 5747.02(A)(4)(b) explains the interaction with a small Ohio income tax base:

> “If the exemptions allowed to an individual under division (A)(3) of this section exceed the taxpayer’s Ohio adjusted gross income less taxable business income, the excess shall be deducted from taxable business income before computing the tax under division (A)(4)(a) of this section.”

Thus, when line 5 is smaller than line 14, line 15 is limited to line 5; when line 5 is zero, Part 3 is not completed and taxable business income is zero. The 3% rate applies only to the resulting line 15. This is what produces zero line 6 and zero business tax in B6 and B8 even though each has a positive Schedule C profit.

---

#### 4. Business loss: entry on the schedule and effect on the deduction

**2024** (`123ef745-1040-bundle-original-fi.pdf`, p. 5; booklet `e87bcf67-it1040-booklet.pdf`, pp. 26–27):

- Schedule of Business Income, line 2: “Enter net profit or loss from a business reported on federal Schedule C. If you have multiple businesses, you must net business losses against business gains.”
- The schedule’s opening instruction says: “If the amount on a line is negative, place a ‘-’ in the box provided.”
- Booklet p. 26 gives the loss example: “Example: Sam has a business that incurs a loss of -$15,000. Sam’s spouse Suzy has a separate business that generates a profit of $10,000. The net Schedule C loss reported on their jointly filed federal return is -$5,000. Thus, they must report -$5,000 on this line.”
- Line 11: “Enter the lesser of line 10 above or Ohio IT 1040, line 1. If negative, enter zero; stop here and do not complete Part 3.”
- Part 2 note: “Use these lines to calculate your Ohio business income deduction. If the amount on line 11 is zero, you do not have a business income deduction or any taxable business income.”

**2025** (`4e6432e2-1040-bundle-original-fi.pdf`, p. 5; booklet `931b21e7-it1040-booklet.pdf`, pp. 26–27): the same line 2, line 11 and Part 2 language, and the same loss example.

Therefore a business loss:

- **does enter** the Schedule of Business Income on line 2, and flows to the negative line 10 total;
- causes line 11 to be entered as zero when the lesser amount is negative;
- produces **no business-income deduction** and **no taxable business income** (Part 3 is not completed).

This is B7: line 2 and line 10 are −$10,000; line 11 is zero; line 13 is zero; line 14 and line 15 are zero. The loss still reduces federal AGI (and therefore Ohio AGI through IT 1040 line 1), but it does not create an Ohio business-income deduction.

---

#### 5. MAGI: exemption amount, credit limits, and the business-income add-back

Both booklets, p. 8, define MAGI identically:

> “Modified adjusted gross income (MAGI) is your Ohio adjusted gross income (Ohio IT 1040, line 3) plus your business income deduction (Ohio Schedule of Adjustments, line 13). If you did not take a business income deduction, your MAGI matches your Ohio adjusted gross income.”

Thus the business-income deduction **is added back** in computing MAGI: `MAGI = IT 1040 line 3 + Schedule of Adjustments line 13`.

The same page says MAGI is needed to determine the:

> “Exemption amount; Retirement income credit; Lump sum retirement credit; Senior citizen credit; Lump sum distribution credit; Child care and dependent care credit; Exemption credit; AND Joint filing credit.”

##### Exemption amount

**2024** booklet p. 17:

> “The personal and dependent exemption is based on your modified adjusted gross income (see page 8):

> | Modified Adjusted Gross Income | Exemption Amount |
> |---|---|
> | $40,000 or less | $2,400 |
> | $40,001 – $80,000 | $2,150 |
> | More than $80,000 | $1,900 |

> Enter your number of exemptions in the spaces provided. Multiply your exemptions by the appropriate amount from above and enter the result on line 4.”

**2025** booklet p. 17:

> “The personal and dependent exemption is based on your modified adjusted gross income (see page 8):

> | Modified Adjusted Gross Income | Exemption Amount |
> |---|---|
> | $40,000 or less | $2,400 |
> | $40,001 – $80,000 | $2,150 |
> | $80,001 - $749,999 | $1,900 |
> | $750,000 or greater | $0 |

> Enter your number of exemptions in the spaces provided. Multiply your exemptions by the appropriate amount from above and enter the result on line 4.”

For the cases here, 2025 MAGI never reaches $750,000, so the 2025 phase-out row does not apply. A joint return has two exemptions (taxpayer and spouse); a single or married-filing-separately return has one. The exemption is the per-exemption table amount times the number of exemptions.

##### Credit income limits

Both booklets, Schedule of Credits p. 28:

> “Many of these credits are based, in part, on your modified adjusted gross income (MAGI). For more information on MAGI, see page 8.”

The exemption credit, for example, uses MAGI less exemptions. 2024 booklet p. 29:

> “To qualify for this credit, your modified adjusted gross income less exemptions must be less than $30,000. The credit equals $20 for each exemption claimed on your return.”

2025 booklet p. 29:

> “To qualify, your modified adjusted gross income (MAGI) less exemptions must be less than $30,000. The credit equals $20 for each exemption claimed on your return.”

None of the cases has MAGI less exemptions under $30,000 (the lowest is B8 at $37,174 − $2,400 = $34,774), so no exemption credit is allowed. No other credit is required by the facts, and the joint filing credit is not claimed. Therefore line 9 is zero in every case.

---

#### 6. Rental real estate income on federal Schedule E: business income or not?

Rental income is **not automatically** business income, and it is **not automatically** nonbusiness income. It is business income only if the rental activity is a trade or business under Ohio’s definition and tests.

Both booklets, pp. 11–12, define business income to include:

> “‘Business income’ is income, including gain/loss, arising from any of the following:

> ● Transactions, activities, and sources in the regular course of a trade or business operation;
> ● Real, tangible, and intangible property if the acquisition, rental, management, and disposition of the property constitute integral parts of the regular course of a trade or business operation;
> ● A partial or complete liquidation of a business …;
> ● Income from certain sales of equity or ownership interests in a business; OR
> ● Compensation and guaranteed payments paid by a pass-through entity … to an investor who directly or indirectly owns 20% or more of the entity.”

The booklets also state the two tests:

> “Business income can be determined by using either test:
> Transactional Test: Looks to the nature, frequency, and regularity of the transaction.
> Functional Test: Looks to if the property was integral to the trade or business, or if it generated business income in the past.”

The booklets then give contrasting rental examples (pp. 11–12):

> “Rental Income and Losses: Debbie owns a rental property. She actively advertises, manages, and maintains the property. Debbie is in the trade or business of property rental. Therefore, her rental income is business income.”

> “Rental Income and Losses: Ryan occupies a home on a golf course. The golf course hosts a two-week tournament every year. Ryan annually takes a vacation to Florida and rents out his home during the tournament. While the rental might be considered regular, Ryan is not in the trade or business of property rental. Therefore, his rental income is not business income.”

Schedule of Business Income line 4, both years, adds:

> “Enter your net business income or loss reported on federal Schedule E. If you have multiple sources of business income, you must net any business losses against any business income. Do not include any guaranteed payments on this line, even if included on federal Schedule E.”

**Conclusion:** rental real estate reported on federal Schedule E is included on the Schedule of Business Income **only when the rental activity is a trade or business** under the definition and either the transactional or functional test. It is not “always” and not “never.” The conditions are active management/advertising/maintenance and regularity sufficient to be in the trade or business of property rental; passive or occasional rental of a personal residence is not business income.

---

#### 7. Rounding instructions

The Ohio instructions and forms say:

- 2024 booklet p. 5, “Common Filing Tips for Paper Filers”: **“Round all figures to the nearest dollar.”**
- 2025 booklet p. 5: same sentence, **“Round all figures to the nearest dollar.”**
- 2024 booklet p. 7, “How Should I Complete My Income Tax Returns?”: **“Round numbers to the nearest dollar.”**
- 2025 booklet p. 7: same sentence, **“Round numbers to the nearest dollar.”**
- 2024 Ohio IT 1040 p. 1 and Schedule of Business Income p. 5: **“Use whole dollars only.”**
- 2025 Ohio IT 1040 p. 1 and Schedule of Business Income p. 5: **“Use whole dollars only.”**

Two specific worksheet lines say something different, but neither is used in these cases:

- 2024 booklet p. 43 and 2025 booklet p. 43, lump-sum retirement credit worksheet, line 9: **“Do not round.”**
- 2024 booklet p. 46 and 2025 booklet p. 46, use-tax worksheet, line 3: **“Round to the nearest dollar.”**

The supplied federal forms do not contain a rounding instruction. In the primary results, the federal Schedule SE amounts are computed exactly (to cents), the half-SE deduction is rounded once to the nearest dollar, and the resulting federal AGI is entered in whole dollars as required by the Ohio return. The alternate note for B3/B4/B5 records the $1 difference that would arise if Schedule SE line 12 were first rounded to whole dollars before taking 50%; no tax line changes in that alternate.

All Ohio line entries in `submission.json` are whole dollars, rounded to the nearest dollar. Line 8a is the bracket computation rounded to the nearest dollar. In B7 2025 the bracket amount is exactly $941.50; it is entered as $942 (the nearest dollar under ordinary half-up rounding, and also the nearest even dollar).

---

#### Case-specific arithmetic and citations

`submission.json` contains, for each of B1–B8 and each year 2024 and 2025:

- the complete line-by-line arithmetic;
- citations to the federal and Ohio form pages, lines and quoted rule language;
- the tax-bracket row used for line 8a;
- any alternate reading.

The principal pattern is:

1. Compute federal half-SE using Schedule SE.
2. `federal_agi = wages + Schedule C − half_SE`.
3. Schedule of Business Income line 2 = Schedule C; line 10 = total; line 11 = lesser(line 10, federal AGI) but not below zero; line 12 = $250,000 or $125,000; line 13 = lesser(line 11, line 12); line 14 = line 11 − line 13; line 15 = lesser(line 14, IT 1040 line 5) or zero if line 5 is zero.
4. IT 1040 line 3 = federal AGI − business-income deduction; MAGI = line 3 + line 13; line 4 = per-exemption amount × exemption count; line 5 = max(line 3 − line 4, 0); line 6 = line 15; line 7 = max(line 5 − line 6, 0).
5. line 8a = bracket tax on line 7; line 8b = 3% × line 15; line 8c = line 8a + line 8b; line 9 = 0; line 10 = line 8c.

---

#### Uncertainties and alternates

1. **W-2 wages and the Social Security wage base.** The facts say “W-2 wages” but do not state what portion is Social Security wages for Schedule SE line 8a. The primary results assume all W-2 wages are Social Security wages. If some wages were not subject to Social Security, the Schedule SE line 9 room would be larger and half-SE could change; the Ohio business-income total would still be the Schedule C amount, but the line 11/line 13 cap could change where federal AGI is the binding cap.

2. **Federal rounding.** The supplied federal forms do not state a rounding rule. The primary results compute Schedule SE in cents and round the half-SE deduction once. For B3/B4/B5, first rounding Schedule SE line 12 to whole dollars before taking 50% could change half_SE by $1 (2024: $12,611 instead of $12,610; 2025: $13,076 instead of $13,075), and would change federal AGI, Ohio AGI, line 5 and line 7 by $1, with no change to line 8a, line 8b, line 8c, line 9 or line 10. The `alternates` arrays for those cases state this.

3. **Schedule C itself.** The supplied documents do not include federal Schedule C or its instructions. The facts’ “Schedule C net profit” is therefore taken as the Schedule C line 31 net profit or loss, with no separate Schedule C expense, depreciation, or character issue to resolve.
