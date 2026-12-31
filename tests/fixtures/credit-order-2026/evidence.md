# 2026 credit limit interactions

**Independent derivation.** Isolated lift 4 order researcher, package
`aqx-2026-lift4-order`, primary sources retrieved 2026-12-27 UTC.
The researcher independently parsed the rate and credit tables and checked
115 hand values. The conductor recomputed 1,708 cells from inputs across
122 rows. The original and committed LF files have SHA-256
`f405f561e9f1e94deb8228649be6caf786c46a4d098b572a1ca7a45855019298`.
See each row's source note and provisional basis. A blank means skipped,
and a zero transfer has a numeric zero on its destination line.

## Dependency order

Start each limit with [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf)
line 18, including AMT. G is a given Schedule 2 line 1a amount only in
worksheet controls. [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf)
line 10 includes it too. Thus line 18 takes the larger of tentative
minimum tax and regular tax plus G.

| Credit | Source | Schedule 3 lines subtracted from 18 |
|---|---|---|
| Care | [2441 instructions](https://www.irs.gov/pub/irs-pdf/i2441.pdf) p. 5 | 1, 6l |
| Elderly | [Schedule R instructions](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) p. 4 | 1, 2, 6l |
| Saver | [Form 8880](https://www.irs.gov/pub/irs-pdf/f8880.pdf) p. 2 | 1, 2, 3, 6d, 6l |
| Child | [Draft 8812 instructions](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf) PDF p. 5, Worksheet A | 1, 2, 3, 4, 6d, 6f, 6l, 6m |

Only lines 2, 6d and 4 can be positive here. Each worksheet stops at zero.
Worksheet B of Schedule 8812 is outside these facts. ACTC uses unused child
credit and earned income. All rows have fewer than three children.

## Boundary and owner controls

A varies G and removes competing credits. B varies ISO, G and itemizing.
C varies the separate filer's living arrangement and AGI around $12,500.
The stipulated Schedule E loss is fully allowed and outside QBI.
D varies the joint wage split and each spouse's active business. Care
uses each owner's wages plus Schedule C less that owner's Schedule SE
line 13. [Draft Publication 503](https://www.irs.gov/pub/irs-dft/p503--dft.pdf)
p. 12 includes profit below the Schedule SE filing threshold. Form 2441
instructions p. 4 refer to Schedule SE line 3. On the $300 controls the
two readings give $105 or zero care credit. The fixture uses inclusion.
The final editions confirm the calculation. On 2026-12-31 UTC we
compared the IRS files against the original drafts with pdftotext,
ignoring the draft cover and watermarks, line wraps and punctuation.

- [Schedule 8812 instructions](https://www.irs.gov/pub/irs-pdf/i1040s8.pdf),
  December 23 footer, SHA-256 `8be36c33bc2a1607e5cbf6665d41e6cba1e83927b4c903490c31725166009105`.
  All 2,822 tokens from the line 13 instructions through the end agree,
  including Worksheet A on page 4 and the earned income instructions
  on pages 7–8. Page 1 describes the Schedule 3-A claim and election.
- [Publication 503](https://www.irs.gov/pub/irs-pdf/p503.pdf), December 10
  footer, SHA-256 `1e2252fc12aa405358ba49a84aa66214ce3fab7738c3363fc1ab3bca73d608f3`.
  All 78 tokens of the self-employment earnings paragraph on page 12 agree,
  including the treatment below $400.

The historical draft flags document the derivation. EIC Worksheet B
still depends on Form 1040 instructions.

[Draft 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
supply Worksheet B for EIC. [Pub 596](https://www.irs.gov/pub/irs-pdf/p596.pdf)
pp. 28–39 supplies printed EIC cells. Use the combined earnings for
Schedule 8812 line 18a per the draft chart. Keep computed products
unrounded, including fractions of a cent on Schedule R. Absolute
tolerance 1e-8 covers binary64 operations at these magnitudes, well below
the credit change at a one-cent AGI step. Columns prefixed `PROV_` include
draft dependencies on Schedule A, Form 8995 and the instruction worksheets.
