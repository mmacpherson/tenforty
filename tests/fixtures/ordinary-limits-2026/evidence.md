# Ordinary income, NIIT, Schedule R and AMT in 2026

**Independent derivation.** Four separate Claude derivers, each without repository
access, worked from the 2026-lift-ordinary-inputs request. The conductor
verified each script and recomputed key lines separately. All input
files retained their LF endings. Intervals, source notes, eligibility and
intermediate calculations are in the CSVs.

| Set | Independent SHA-256 | Repository SHA-256 |
| --- | --- | --- |
| signed | `5c7269142b80e4dd231c7f5529be5ed1d41e376b9c5e0f03a15921a595cd38bc` | `5c7269142b80e4dd231c7f5529be5ed1d41e376b9c5e0f03a15921a595cd38bc` |
| niit | `201025d497bd77c1552021cee174d6c91d5803cb568913f980d76fbe9ed65140` | `201025d497bd77c1552021cee174d6c91d5803cb568913f980d76fbe9ed65140` |
| schr | `0dfa5a9010667b719fc856a3586bb98714d46adec4527c203d7ea6f3f23059bf` | `0dfa5a9010667b719fc856a3586bb98714d46adec4527c203d7ea6f3f23059bf` |
| amt | `12f2871188b5d2246d36c8d666cba34d574f6aa07b747c8d9189cf342b265a83` | `12f2871188b5d2246d36c8d666cba34d574f6aa07b747c8d9189cf342b265a83` |

## Input and line coverage

| Group | Inputs and boundaries | Additional lines compared where populated | Numeric cells |
| --- | --- | --- | ---: |
| signed · 55 | Wages through $5 million, line 8s exclusions plus 8z, interest, dividends, allowed rent, tips, overtime and car interest | Schedule 1 lines 5, 9, 10, 15, 26, Schedule 1-A lines 1, 3, 9, 13–15, 21, 25–27, 30, 34–36, 40–44 and 6251 line 4 before and after adjustment | 2,574 |
| niit · 84 | Interest, ordinary dividends, passive rental net, exempt interest, noninvestment other income at threshold triples for all statuses | Form 8960 lines 1, 2, 4a/c, 8, 12–17 and Schedule 2 line 6 | 6,087 |
| schr · 138 | Dates of birth, blindness and MFS living arrangement across eight shapes, credit extinction, tax onset and repayment controls | Schedule R lines 10, 12, 14–22, limit worksheet lines 1 and 3, Schedule 3 lines 6d, 7 and 8, Schedule 2 lines 1a and 1z | 8,289 |
| amt · 75 | ISO preference at first AMT, rate bands and exemption edges, plus age, blindness and Schedule 1-A combinations | Form 6251 lines 2i and 4 before and after adjustment, Schedule 2 lines 2–3 and 1040 lines 17–18 | 4,609 |

Common checks include 1040 lines 1a/z, 2a/b, 3a/b, 8–10, 11a/b, 12e/f, 13a/b, 14–23 and 24a, Form 6251 lines 1a/b, 2a, 4–7 and 9–11, Form 8959 lines 1–18 and Schedule 2 lines 2–4, 11, 15, 17b/d, 20–21 where populated. Another 161 earlier wage cases check Form 6251 line 4 before adjustment.

## How to read the controls

- Signed rows supply wages in boxes 1 and 5 by stipulation. Subtract
  the magnitude of 8s from 8z to obtain the line 9 contribution.
  For the mixed 8s and 8z row the prepared path checks line 9 and tax. A
  second graph check supplies both original components, checks 8z and
  rechecks the total and tax. Final Schedule 1 prints the parentheses and the line 9 summation. The
  negative-entry instructions and EIC waiver election details remain
  provisional. Do not infer a waiver, FICA treatment or EIC election
  from a signed amount. The draft 1040 instructions also list a narrow
  negative 8z use for corrective distributions. Older negative 8z tests
  remain arithmetic controls. Rental losses are fully allowed by stipulation.
- [26 USC 1411(a), (b) and (d)](https://www.law.cornell.edu/uscode/text/26/1411)
  settles the threshold columns marked PROV in the NIIT file. Joint and
  surviving spouse use $250,000, separate $125,000 and others $200,000.
  There is no section 911 adjustment here. Multiply the lesser of positive
  investment income and positive MAGI excess by 3.8%. Group D tests
  signed passive losses on line 4a as stipulated arithmetic. The negative
  entry wording appears in the draft instructions on page 8.
- Schedule R page 2 and its instructions pages 1 and 4 supply the age
  route and credit limit. The eligible rows use boxes 1, 3, 7 or 8.
  Subtract half the AGI excess, then apply 15% to the positive balance
  and limit to available tax. With no other line 18 tax, line 19 reaches
  zero before wages yield regular tax in every eligible shape. All 37
  repayment controls supply Schedule 2 line 1a directly to the graph.
  Two have MFS spouses living together and receive no credit. The other
  35 exercise positive credit and the tax limit. The Tax Table method
  in the Schedule R file has independent support in Pub. 1040 page 2.
- For 6251 page 1, add ISO on line 2i. Use the 50% exemption phase-out
  under [26 USC 55(d)](https://www.law.cornell.edu/uscode/text/26/55)
  and Rev. Proc. 2025-32. Preserve the separate-return add-back as
  provisional pending final line 4 instructions. Four AMT and two signed
  rows above $640,200 exercise the draft adjustment as graph controls
  after checking refusal. In the two signed cases the final tax is
  independent of the adjustment. The AMT deriver redid four initial hand
  checks after verification found errors. The conductor separately
  recomputed the AMT and total tax for all 75 cases.
- Use printed Tax Table rows and Tax Computation Worksheet bands in
  Pub. 1040 pages 2–15. Keep products unrounded, including fractional
  cents on Schedule R and at the first positive AMT. Absolute tolerance
  $0.00000001 allows eleven binary64 ulps at $2^22 for intermediate
  operations. Relative tolerance is zero. Blank cells skip a line. A
  printed zero is compared.

The source log includes prior editions consulted to check availability.
The final URLs for i1040gi, i6251 and i8960 served 2025 editions.

## Snapshots retrieved 2026-12-26 UTC

| Source | Sets | SHA-256 |
| --- | --- | --- |
| [PLAW-119publ21.htm](https://www.govinfo.gov/content/pkg/PLAW-119publ21/html/PLAW-119publ21.htm) | amt | `84000b07c382db50ead04ce65b70983e2dcd699a931d80cd3d2edac584e9004d` |
| [USCODE-2024-title26-subtitleA-chap1-subchapA-partVI-sec55.htm](https://www.govinfo.gov/content/pkg/USCODE-2024-title26/html/USCODE-2024-title26-subtitleA-chap1-subchapA-partVI-sec55.htm) | amt | `c17459905d8964ec3bfd75074877bd8392306b4619f4b81875f276a2a2d9b762` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | signed, niit, schr | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | signed, niit, schr, amt | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | niit | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [n-14-07.pdf](https://www.irs.gov/pub/irs-drop/n-14-07.pdf) | signed | `3adc93a51265b823f5b4f724def03c7a1aab7defe7cb48ac56f449f30e8e60eb` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | signed, niit, schr, amt | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | signed, niit, schr, amt | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040es.pdf](https://www.irs.gov/pub/irs-pdf/f1040es.pdf) | niit | `396ffad25baa737b33a67d27624f7444be3ac4e7245d287aebe5f89864f90b54` |
| [f1040s.pdf](https://www.irs.gov/pub/irs-pdf/f1040s.pdf) | schr | `17b661981490833a336288a334f7625b5599440cf765025e359f659daf217032` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | signed, niit, schr | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | signed, niit, schr, amt | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | signed, niit, schr, amt | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040s3.pdf](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | schr | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | signed, niit | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [f1040se.pdf](https://www.irs.gov/pub/irs-pdf/f1040se.pdf) | signed, niit | `e42733cb9e7e8de228a0d8d98a0194600d62d344db5e41c77fe3f8b66e64dafa` |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | schr | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | signed, niit, schr, amt | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | signed, niit, schr, amt | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | niit | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [i1040gi.pdf](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | schr | `482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a` |
| [i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | schr | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [i6251.pdf](https://www.irs.gov/pub/irs-pdf/i6251.pdf) | schr | `b130e87362006177794ac29affd2637652cc4c8c03e54227891e2d1b9c976753` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | signed, niit | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [iw2w3.pdf](https://www.irs.gov/pub/irs-pdf/iw2w3.pdf) | signed | `d16b9f506f039f5af24f01fad699b0b60d392ac7920fcff528c7d97740c792b6` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | signed, niit, schr, amt | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [p17.pdf](https://www.irs.gov/pub/irs-pdf/p17.pdf) | niit | `2d2381d62c7c77ed4b64b83ac23c28ed85b7c8304eb580c09bd9fd660be0840b` |
