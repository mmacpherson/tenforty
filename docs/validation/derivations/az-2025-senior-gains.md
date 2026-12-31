# Arizona Form 140: 2025 senior deduction and post-2011 gains

Evidence kind: **Independent derivation**. Derived 2026-12-16 from the official
documents below only, with no tenforty code or output, by
DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash separately; the conductor (Claude
Fable 5.2) recomputed every figure from the same documents.

- S1 to S6: the two derivations agree on every line.
- G1, G2, G4, G6: **one derivation** (DeepSeek) plus the recomputation. GLM
  gave these under-65 filers the age exemption and senior deduction; its
  capital gain lines 20 to 24 agree.

Full-year residents, standard deduction, no other additions or subtractions;
every optional subtraction is claimed. "New" means from assets verifiably
acquired after December 31, 2011. Line 23 is supplied to tenforty as
`state_facts.AZ(post_2011_long_term_capital_gains=...)`.

| Case | Year | Facts | Line 45 | Line 52 | Evidence |
|---|---|---|---:|---:|---|
| S1 | 2025 | Single 65+, wages 60,000 | 36,150 | 904 | both derivers and recomputation |
| S2 | 2025 | Single 65+, wages 100,000 | 77,650 | 1,941 | both derivers and recomputation |
| S3 | 2025 | Joint, both 65+, wages 170,000 | 124,700 | 3,118 | both derivers and recomputation |
| S4 | 2025 | Joint, filer 65+, wages 90,000, one dependent aged 20 | 50,400 | 1,235 | both derivers and recomputation |
| S5 | 2025 | Married filing separately, 65+, wages 60,000 | 42,150 | 1,054 | both derivers and recomputation |
| S6 | 2025 | Head of household 65+, wages 80,000, one child aged 10 | 48,575 | 1,114 | both derivers and recomputation |
| G1 | 2024 | Single under 65, wages 60,000, long-term gain 10,000, all new; line 23 10,000 | 52,900 | 1,323 | DeepSeek and recomputation |
| G1 | 2025 | Single under 65, wages 60,000, long-term gain 10,000, all new; line 23 10,000 | 51,750 | 1,294 | DeepSeek and recomputation |
| G2 | 2024 | Single under 65, wages 60,000, long-term gain 10,000, 4,000 new; line 23 4,000 | 54,400 | 1,360 | DeepSeek and recomputation |
| G2 | 2025 | Single under 65, wages 60,000, long-term gain 10,000, 4,000 new; line 23 4,000 | 53,250 | 1,331 | DeepSeek and recomputation |
| G4 | 2024 | Single under 65, wages 60,000, new long-term gain 10,000, short-term loss 4,000; line 23 10,000 | 48,900 | 1,223 | DeepSeek and recomputation |
| G4 | 2025 | Single under 65, wages 60,000, new long-term gain 10,000, short-term loss 4,000; line 23 10,000 | 47,750 | 1,194 | DeepSeek and recomputation |
| G6 | 2024 | Single under 65, wages 60,000, new long-term loss 5,000, no line 23 amount | 42,400 | 1,060 | DeepSeek and recomputation |
| G6 | 2025 | Single under 65, wages 60,000, new long-term loss 5,000, no line 23 amount | 41,250 | 1,031 | DeepSeek and recomputation |

## Open question: line 23 above the net gain

The worksheet takes the net long-term gain from post-2011 assets "included in
federal adjusted gross income" and does not say whether a pre-2012 long-term
loss, or a larger short-term loss, reduces it. DeepSeek enters the full
post-2011 gain (20,000 with a 15,000 old loss; 5,000 with a 9,000 short-term
loss); GLM enters 5,000 and 0. No such case is pinned. tenforty takes the
filer's line 23 amount as given and applies no cap.

## Sources

| file | url | sha256 |
|---|---|---|
| 19c689a1-form-140-optional-tax-tables.html | https://azdor.gov/forms/individual/form-140-optional-tax-tables | 19c689a126c7b4af098670e61bb960947dc02e23bc975d8f4d1b4c0856414e2b |
| 48de6f99-middle-class-tax-cuts-package-mctcp-worksheet.html | https://azdor.gov/forms/individual/middle-class-tax-cuts-package-mctcp-worksheet | 48de6f995d15c2a6a1ef2cdb2f450788681b7b3b82eb92e7fba33886a69f16b7 |
| 3bcbe354-FORMS_INDIVIDUAL_2024_140_f.pdf | https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2024_140_f.pdf | 3bcbe35485f97d5291363a3c855a4d4df783f12b152ea76704475e846f63d02c |
| 595cf408-FORMS_INDIVIDUAL_2024_140i.pdf | https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2024_140i.pdf | 595cf4083cea1b1b959aa29123818083b32b2579ab9e31eff45382dc6cd1352d |
| 2acdda2a-FORMS_INDIVIDUAL_2025_140_f.pdf | https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140_f.pdf | 2acdda2a07ab46d7f6bd701618e63d1af8d45ac7921c38572a740940437edf84 |
| fc5de97b-FORMS_INDIVIDUAL_2025_140i.pdf | https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf | fc5de97b82a807ea89296e4512985ff0a5b01bc9253682a3022c59d810fdfa04 |
| 7c862959-FORMS_INDIVIDUAL_2025_MCTCP.pdf | https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_MCTCP.pdf | 7c862959fb8b2107504644ceb38a62e0c4d3564e3395f29b0c181d8ee8926492 |
| d9fa8bcd-f1040s1a.pdf | https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf | d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54 |
| 0a7a5435-f1040--2024.pdf | https://www.irs.gov/pub/irs-prior/f1040--2024.pdf | 0a7a54354283044cb41373c6faabfa50955d44bdf91b4b76fa1ca2bf13f6d718 |
| 3d31c226-f1040--2025.pdf | https://www.irs.gov/pub/irs-prior/f1040--2025.pdf | 3d31c226df0d189ced80e039d01cf0f8820c1019681a0f0ca6264de277b7e982 |
| 5a006b1a-f1040sd--2024.pdf | https://www.irs.gov/pub/irs-prior/f1040sd--2024.pdf | 5a006b1a9a17c19af294a3da0971528276598e6a54ac4ca1670656d71476b6f5 |
| 90564c8b-f1040sd--2025.pdf | https://www.irs.gov/pub/irs-prior/f1040sd--2025.pdf | 90564c8b7e49280363612639b804d113ebedb516c2e87c70649f29c844da1d2e |
| 64f97b38-f1040s1a--2025.pdf | https://www.irs.gov/pub/irs-prior/f1040s1a--2025.pdf | 64f97b38ff4218e2f188fd55a8aab7043556687487c82bbefe0b6dd1a956ecd4 |
| 482e9c48-i1040gi--2025.pdf | https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf | 482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a |

## Statutory confirmation for 2025

[H.B. 4168, Laws 2026, chapter 140](https://www.azleg.gov/legtext/57leg/2R/laws/0140.pdf)
added paragraph 35 to A.R.S. § 43-1022, effective for tax years beginning
after December 31, 2024. This applies retroactively to the 2025 return.
The Middle Class Tax Cuts Package worksheet takes the enhanced senior
deduction from federal Schedule 1-A line 37 to Form 140 item V on page 6,
part of line 36. The January booklet predates this change.
