# 2026 business income above the simplified deduction threshold

**Independent derivation.** The lift 3 high-income deriver worked from
2026-lift3-business-inputs.md without repository or tax software access.
Offline verification checked 27 hashes, 120 quotations, 1,940 Tax Table
rows, 83 hand checks and a byte-identical rebuild. The conductor separately
checked 1,752 cells. Both files use LF.

| File | SHA-256 |
| --- | --- |
| aqx-2026-lift3-high/cases.csv | `05306e480651124006b65fc7c52805635f8541a3cf09fee9314d1ca32064f02a` |
| cases.csv | `05306e480651124006b65fc7c52805635f8541a3cf09fee9314d1ca32064f02a` |

| Inputs | Rows | Principal lines checked |
| --- | ---: | --- |
| Wages around the phase-in, both business classes, five filing statuses | 80 | 1040 lines 11a, 13b, 15, 16, 24a and the Form 8995 or 8995-A calculation |
| $1,500 profit and additional boundary pairs | 42 | Active QBI, 8995-A lines 2, 3, 22, 23, 26, 37, 40 and 41 where reached |
| Two owners, including losses, zero profit and Auto with gains | 8 | Both Schedules SE, Schedule 1 line 15, pre-QBI income and routing. Four require unsupported two-business 8995-A |
| Long-term gain, interest, ISO and deduction elections | 8 | Schedule D, net capital gain for QBI, preferential tax, Form 6251 and 1040 line 24a |
| SALT phase-down and Auto | 4 | Schedule A lines 5e and 18, income before QBI, 13b and 24a |
| Profit $400,000 and one cent above, with and without interest and ISO | 8 | SE tax, minimum deduction, AMT, NIIT and total tax |

## Arithmetic and scope

Each owner subtracts their own Schedule SE line 13 from Schedule C profit.
Draft Form 8995 instructions p.6 line 11 and draft Form 8995-A instructions
pp.6–7 use income before QBI. Subtract lines 12e, 12f and 13a from 1040
line 11a, with itemized amounts before section 68. No row needs section 68.
Rev. Proc. 2025-32 §4.26 p.22 gives thresholds of $403,500 joint, $201,775
married separate and $201,750 otherwise. Equality stays on Form 8995.
The joint equality test uses the $32,200 standard deduction (Rev. Proc.
2025-32 §4.14) and profit below Schedule SE line 4c's stop.

Draft Form 8995-A pp.2–3 Parts II–III apply the excess divided by $75,000
($150,000 joint), capped at one. With no W-2 wages paid by the business
and zero qualified property basis, multiply 20% of positive QBI by the
remaining fraction. A specified service trade or business (SSTB) first
multiplies QBI itself by that fraction under Schedule A (8995-A) p.2
lines 5–11. Part IV limits the result to 20% of the positive difference
between pre-QBI income and net capital gain (qualified dividends plus
the positive lesser of Schedule D lines 15 and 16). Lines 40–41 apply
the $400 minimum last if active QBI reaches $1,000.

**Provisional conflict.** The primary reading applies 26 USC 199A(d)(3)
before testing SSTB income under 199A(i). Using full QBI for the test
changes 14 rows. Retain the ALTmin_ and PROV_ALTmin_ fields for review
against final instructions and exclude them from expectations. The stat_
and PROV_ comparisons can share nodes. They measure the same deduction.
All 146 computed rows depend on draft forms. The four controls supply
only upstream evidence and require refusal at us_form_8995_Over.

Keep the exact ratios through the worksheets. Parse both decimal and n/d
cells with Fraction before comparison. The absolute $1e-8 tolerance is
for final conversion of unrounded products and ratios only, as in the
[owner cases](../owners/evidence.md). Blank cells have no expectation.
The [gains fixtures](../../gains-2026/amt/evidence.md) cover the regular
and AMT worksheet transfers. Both interpretations of the last group's
interest and ISO inputs are separate cases.

## Exact Tax Table edges

The independent review of #674 supplied a Single household family with
$40,000 profit, wages of $62.50 × n less $21,074.09 for n from 338 to
593, and wholly qualified dividends of $5,000, $123.45, $0.01 or $777.77.
Schedule SE lines 4a and 10–13 give $40,000 × .9235 × .153 = $5,651.82
and a $2,825.91 deduction. After the $16,100 standard deduction, the
income limit on Form 8995 lines 11–15 leaves 80% of $62.50 × n as the
ordinary base. Qualified dividends stay in the zero band. Each base is
exactly the start of a $50 row. Pub. 1040 Tax Table, Single column,
$16,900 through the row beginning at $29,650, agrees with Rev. Proc.
2025-32 §4.01 p.11 at every midpoint (the independent high derivation
checked the table). Compute $1,240 plus 12% of the midpoint excess over
$12,400. Each excess is a multiple of $25, so the tax is integral.

A structural control subtracts $50 of wages and adds $40 of long-term
gain entirely in collectibles. The QBI income limit falls by $10.
Taxable income and the ordinary Tax Table row therefore stay fixed.
Compare the exact table cell on both worksheet lines (Q22 or D44)
and apply the same output conversion tolerance to the whole return.

### Large preferential income

The independent #669 differential supplied two more cases during #674
review. Rev. Proc. 2025-32 §§4.01, 4.03 and 4.14 give the rates, capital
gain thresholds and standard deductions. Use Pub. 1040 rows starting
at the bases below for worksheet line 22, then add lines 18 and 21
and Form 8960 line 17. Neither case has AMT or Additional Medicare Tax.

- Head of household has $90,350 less $24,150, leaving $66,200.
  At midpoint $66,225 the table gives $7,593. Qualified dividends and
  net gain total $312,880.41. Adding 15% of that and 3.8% of
  $203,230.41 gives $62,247.81708.
- Married separate has $65,550 less $16,100, leaving $49,450.
  At midpoint $49,475 the table gives $5,689. The preferential
  $328,990.16 splits into $257,400 at 15% and $71,590.16 at 20%.
  Add 3.8% of $269,540.16 to reach $68,859.55808.

The companion structural test varies long-term gain from $300,000 to
$1,250,000. Moving $100 from wages to collectibles preserves the ordinary
row on the second worksheet. These comparisons check row stability.

## Retrieved sources

| File | Retrieved UTC | SHA-256 |
| --- | --- | --- |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T01:58:12Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T01:58:12Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [f8995a--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995a--dft.pdf) | 2026-12-27T01:58:13Z | `ab37e54f8be99cbc3a2e3c338324b9450e51c4ea8ebbd8fc9a752ce7fab43a49` |
| [i8995a--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995a--dft.pdf) | 2026-12-27T01:58:13Z | `1f546f38ae4650ab4026ed8c8a61dfd93a457d52d0c429c0a8eefeebae8f97df` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T01:58:19Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f8995aa--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995aa--dft.pdf) | 2026-12-27T01:58:24Z | `b3de8da56451b067a23bce66c6d46a791eae3559c248888843eda4b561b6bdf3` |
| [f8995ab.pdf](https://www.irs.gov/pub/irs-pdf/f8995ab.pdf) | 2026-12-27T01:58:24Z | `836460c0d7b5e17682a92e61147440336bda63b573f672d0cda0ebd276bc453f` |
| [f8995ac.pdf](https://www.irs.gov/pub/irs-pdf/f8995ac.pdf) | 2026-12-27T01:58:25Z | `30074d5ce00204c6ab09a6146b95043f1e4f81cf6849590dc2caab08b09ae99b` |
| [f8995ad.pdf](https://www.irs.gov/pub/irs-pdf/f8995ad.pdf) | 2026-12-27T01:58:25Z | `993afb4447fb6d0de29319bc26e811f6cc5c19dde6b28dad818c42f13a71d8ad` |
| [usc26-199A.html](https://www.law.cornell.edu/uscode/text/26/199A) | 2026-12-27T01:59:09Z | `06f20c96b0da69dbdccbe88bd015777b0782fa0985aaaf8aa40266542844df38` |
| [usc26-68.html](https://www.law.cornell.edu/uscode/text/26/68) | 2026-12-27T01:59:10Z | `4915f8f83745b27f7fb9e309f216278321655b1fff00d81f6094bdbecd655fad` |
| [usc26-164.html](https://www.law.cornell.edu/uscode/text/26/164) | 2026-12-27T01:59:11Z | `a999141f1ac0f7dacfa91304df2bf34ae2f85c4c78c7766722066471cae08e93` |
| [usc26-55.html](https://www.law.cornell.edu/uscode/text/26/55) | 2026-12-27T01:59:11Z | `abb9f5e491e892fdacce5f127bef4758a6e53ec4f6ab263966cfd1d77774cef8` |
| [usc26-1411.html](https://www.law.cornell.edu/uscode/text/26/1411) | 2026-12-27T01:59:12Z | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
| [usc26-63.html](https://www.law.cornell.edu/uscode/text/26/63) | 2026-12-27T01:59:12Z | `56e2a39debef03785018a194e0eb526f419121c240b64a7f976f5305c05fbcb8` |
| [usc26-1402.html](https://www.law.cornell.edu/uscode/text/26/1402) | 2026-12-27T01:59:13Z | `3d1b43cc2de1277979798ea840ad16139a2ffa3f2bd6efe6812136c0615aa1e9` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T02:00:36Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T02:00:37Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T02:00:38Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T02:00:39Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T02:00:39Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T02:00:40Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | 2026-12-27T02:00:41Z | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T02:00:41Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [i1040sd--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf) | 2026-12-27T02:00:42Z | `19edf0b79b86bd5b0ea16c7d989618eee7cffd448b8c593c62b9059bafc4758a` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T02:00:42Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T02:00:42Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T02:00:43Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T02:00:43Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T02:00:44Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T02:00:44Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T02:00:45Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T02:00:45Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [i1040tt.pdf](https://www.irs.gov/pub/irs-pdf/i1040tt.pdf) | 2026-12-27T02:00:46Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |

### Fractional amounts on either side of a row

**Independent derivation and published table rows.** AGY's 2026 review
on December 27 supplied a Single filer with $43,223.17 wages, $45,565.11
profit and $1,000 deductible vehicle interest. Schedule SE lines 4a and
10–13 leave a fraction 1 − .9235 × .153 / 2 of profit. Form 8995 lines
5 and 15 give 20% of that net amount. The income cap exceeds the component
in all three cases. Subtract $16,100 and $1,000 from wages and add 80%
of net profit. At wages $39,925.91 and profit $50,000 the result is exactly
$60,000. AGY's pair gives $59,999.999999998. Reflect both inputs about the
exact pair to get $36,628.65 and $54,434.89, yielding $60,000.000000002.
[Pub. 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf), Single column,
pp. 9–10, prints $7,907 for $59,950 to under $60,000 and $7,918 for
$60,000 to under $60,050. See the [source ledger](../minimum/evidence.md)
for the December 27 retrieval and digest.

AGY also supplied a joint return with two qualifying children. Subtract
the same half-tax fraction from $29,623.26 profit. Add $5,002.89 wages
and $128,300 qualified dividends, then subtract $32,200 and the $400
minimum. The [qualified dividends worksheet](../../gains-2026/qualified/evidence.md)
gives 15% of $128,233.333333335 less the $98,900 zero-rate band.
Schedule 8812 line 14 uses $4,400, leaving exactly $0.00000000025 on
Form 1040 line 22. Compare the converted balance directly. A dollar
tolerance would miss a zero result.
