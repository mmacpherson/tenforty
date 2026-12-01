# Mississippi 2025 self-employment and status tie witnesses

Independent derivation, 2026-11-30, frozen before any resolved-graph comparison. Sources: [2025 IRS Schedule SE](https://www.irs.gov/pub/irs-prior/f1040sse--2025.pdf), p.1 lines 2–13; [2025 IRS Form 1040 instructions](https://www.irs.gov/instructions/i1040gi), “Rounding Off to Whole Dollars”; [2025 Mississippi Form 80-100 instructions](https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100251%202.pdf), printed pp.5–7, 10–14, 22 and 27. Prior unrelated branch code and Mississippi structural inventory were reviewed; the amounts below derive from these official forms and independent arithmetic, not engine output. The archived source-first review identity is `2026-11-30-yxun7-ms-legal-se-natural.md`, SHA-256 `8fe3f4a05aa76598aba3442608ef51bc03d8dfac65a2870af34cd5c48033ab63`.

## Single ordinary self-employment return

Assume full-year Mississippi resident, Single, under 65, not blind or a dependent, no dependents or other income/adjustments, ordinary nonfarm sole proprietor with $400,000 gross receipts and no business expenses, no Social Security W-2 wages, no optional SE method or special exclusions, and Single standard deduction. Federal Schedule C profit is $400,000. Schedule SE line 6 is 400,000×0.9235 = 369,400. The Social Security cap is 176,100: line 10 is 176,100×0.124 = 21,836.40; line 11 is 369,400×0.029 = 10,712.60; line 12 is 32,549.00 and line 13 is 16,274.50. The permitted whole-dollar federal convention instead enters 21,836 and 10,713, the same line-12 sum 32,549 and line-13 16,275. Under either federal presentation, Mississippi whole-dollar L61 is **16,275**.

Mississippi page-2 L39 and L49 are 400,000; L65 is 16,275, so L66/L13 is **383,725**. Single standard deduction 2,300 and exemption 6,000 produce L16 **375,425**. Taxed balance above the first 10,000 is 365,425; 365,425×0.044 = 16,078.70, so L17 and, assuming no state credits or penalties, L21 are **16,079**. The separate federal Additional Medicare Tax can apply above the Single threshold and is not included in Schedule SE line 13 or these state-line values. No federal total tax, refund or payment is asserted.

## Status-specific wage ties

For each separate full-year resident scenario, assume $2,875 taxed balance and no other state income, adjustments, credits or penalties. Mississippi's 4.4% product is $126.50, and the official whole-dollar rule enters **$127**. Single/MFS taxpayer is under65, not blind and has no dependents. For MFS both spouses qualify to use the standard deduction. For MFJ use one earner and spouse with zero income, both under65/not blind, and allocate the joint standard deduction and exemption to the earner. For HoH/QSS the taxpayer meets the actual Mississippi head-of-family requirements, including one qualifying dependent child living with them for the whole year; QSS separately meets federal qualifying-surviving-spouse requirements. Additional federal child-related effects are outside the asserted state tax line.

| Scenario | Wages | MS standard | MS exemption | L16 | L17/L21 |
|---|---:|---:|---:|---:|---:|
| Single | 21,175 | 2,300 | 6,000 | 12,875 | 127 |
| MFS | 21,175 | 2,300 | 6,000 | 12,875 | 127 |
| MFJ | 29,475 | 4,600 | 12,000 | 12,875 | 127 |
| HoH | 25,775 | 3,400 | 9,500 | 12,875 | 127 |
| QSS meeting MS head-of-family conditions | 25,775 | 3,400 | 9,500 | 12,875 | 127 |

The private resolved-graph witnesses must supply actual MFJ AGI columns 29,475 and 0 explicitly, plus the household wage; the columns sum exactly to page-2 AGI. HoH/QSS require an actual dependent and true head-of-family eligibility, not a dependent invented by the adapter. Federal QSS alone does not establish Mississippi head-of-family eligibility. The manifest's state facts and `Require` predicates are integration constraints; the official sources above, not those predicates, establish the arithmetic. The private batch evaluator does not itself execute `Require` checks, so those checks need a separate runtime witness. The MFS spouse-election fact is a legal assumption and is not represented by the raw fact interface in this private point request.

These witnesses cover specified line values only. They do not establish public natural-input preparation, the exact direct cut, state scope, all filing cases, or the existing xfail's flip.
