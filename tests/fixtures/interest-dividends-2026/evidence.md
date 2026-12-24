# Single and joint wage households with interest and ordinary dividends, 2026

Claude independently derived all 31 cases on 2026-12-24 UTC from the
sources below without access to tenforty code or results. A separate
review reran 136 hand checks and recomputed line 16 for seven households.
The CSV retains 54 fields per case, including the admission decision.
The five refusals are S3-hi, J3-hi, S4-wage, J4-wage and S4-qdiv.
Blank fields represent absent or uncompleted amounts.

## Inputs and carries

Each person has one W-2 with box 5 equal to box 1 in these fixtures.
Assume ordinary covered wages, the basic standard deduction, no dependents
or EIC children, no adjustments, no credits and no other income. Each
household has at most one domestic payer of each investment income type.
There are no special interest exclusions, nominee amounts, foreign
accounts or trusts, capital gain distributions or MAGI adjustments.

[Schedule B](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf), lines 1–6,
and its [instructions](https://www.irs.gov/pub/irs-pdf/i1040sb.pdf),
page 1, give the two carries. Interest on line 2 less zero excluded
interest on line 3 flows through line 4 to [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf)
line 2b. Ordinary dividends flow through line 6 to line 3b.
Form 1099-DIV box 1b must be explicitly zero. The CSV's filing indicator
tests each income type separately for more than 1,500. The graph uses the
same arithmetic on both sides and makes no filing decision.

Add wages, taxable interest and ordinary dividends for line 9 and AGI.
The wage floors of 19,540 and 26,820 joint apply to wages alone
([Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
§4.06). Subtract the standard deduction of 16,100 or 32,200 joint
(§4.14) to obtain line 15 in the admitted cases.

## Tax method and boundaries

The existing **OrdinaryRoute** requirement remains provisional for these
interest and dividend cases. The [2026 Form 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf),
page 39, were a draft on retrieval. The comparison assumes the ordinary
route explicitly. S4-qdiv is refused before lookup.

[Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf), pages 2–15,
supplies the Single and joint Tax Table columns below 100,000 and worksheet
sections A and B at or above it. Group 1 crosses table row boundaries at
60,400 and 44,300 of taxable income. Group 2 crosses the worksheet boundary.
Keep the unrounded products, including fractions of a cent. The absolute
tolerance of 1e-8 dollars accommodates binary64 arithmetic (100 operations
at 500,000 times 2^-53 is below 6e-9) while resolving the worksheet
increments on one cent of income.

[Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf), lines 1a–11,
adds back the standard deduction. [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf),
lines 1–12, uses Medicare wages alone here. Both additional taxes are
zero for the admitted households. Line 24a therefore equals line 16.

Group 3 checks the limit of the zero net investment income tax cases.
Under [26 USC 1411(a), (b) and (d)](https://www.govinfo.gov/content/pkg/USCODE-2024-title26/html/USCODE-2024-title26-subtitleA-chap2A-sec1411.htm),
MAGI here equals AGI. [Form 8960](https://www.irs.gov/pub/irs-pdf/f8960.pdf),
lines 12–17, uses only the excess over 200,000 or 250,000 joint.
Equality is admitted. The next cent triggers a refusal. The CSV's
Form 8960 columns document the independent boundary calculation only.
