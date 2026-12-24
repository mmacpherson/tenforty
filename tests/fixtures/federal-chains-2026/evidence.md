# 2026 federal credit and employment tax chains

Independent derivation by Claude from the IRS forms, with exact decimal arithmetic and no rounding (none of the four sources states a rounding rule). No tenforty code or output was used. The checks allow 1e-9 dollars for binary64 arithmetic. At $205,000 the spacing is below 3e-11 dollars. The tolerance covers conversion, subtraction at thresholds and the remaining products and sums.

## Carry rules

- **Schedule SE stop.** When line 4c is under $400 the form says "stop; you don't owe self-employment tax". Cases E03 (loss) and E04 (433.13 × 0.9235 = 399.995555) stop: `SE_stop` = 1 and lines 6 to 13 are blank, not zero. Form 8959 line 13 is then zero ("If you had a loss, enter -0-" covers E03; for E04 there is no line 6 to carry, which I read as zero; the form does not say so in words). E05 (433.14 × 0.9235 = 400.00479) continues.
- **Form 8959 line 13 takes Schedule SE line 6**, not line 8. Line 12 is lines 7 plus 11 (wages and RRTA parts); line 18 is the self-employment part. RRTA compensation has its own threshold on line 9 and does not reduce the line 14 threshold; only line 4 (Medicare wages) does.
- **Credit chain order.** Form 2441 line 11 is entered on Schedule 3 line 2, and the Form 8880 worksheet subtracts Schedule 3 lines 1, 2, 3, 6d and 6l. The Form 2441 worksheet subtracts only lines 1 and 6l. So the care credit is figured first and reduces the saver's limit; the reverse never happens.
- In C07 the spouse's earned income is zero with no student or disability deemed-income election, so Form 2441 line 6 is zero.

## Credit chain (`credit-chain.csv`)

Joint return, AGI 45,000 on both forms, one qualifying person, earned income 25,000 and 20,000, each spouse 2,000 of line 2 deferrals, no IRA contributions or distributions, Schedule 3 line 1 = 100, line 3 = 200, line 6d = 0, line 6l = 50.

- Form 2441: line 3 = min(expenses, 3,000); line 6 = least of line 3 and the two earned incomes, floored at zero; line 8 = .35 (joint column, over 43,000 not over 150,000); line 9a = line 6 × .35; line 10 = line 18 − (100 + 50), floored at zero; line 11 = smaller of 9a and 10.
- Form 8880: line 7 = 2,000 + 2,000 (or 2,000 in C07); line 9 = 0.5 (joint column, not over 48,500); line 10 = line 7 × 0.5; line 11 = line 18 − (100 + care credit + 200 + 0 + 50), floored at zero; line 12 = smaller of 10 and 11.

| id | line 18 | care L11 | saver L11 | saver L12 |
|---|---|---|---|---|
| C01 | 4,000 | 1,050 | 2,600 | 2,000 |
| C02 | 2,000 | 1,050 | 600 | 600 |
| C03 | 1,400 | 1,050 | 0 | 0 |
| C04 | 700 | 550 | 0 | 0 |
| C05 | 150 | 0 | 0 | 0 |
| C06 (expenses 0) | 2,000 | 0 | 1,650 | 1,650 |
| C07 (spouse earned 0, spouse deferral 0) | 2,000 | 0 | 1,650 | 1,000 |

## Self-employment chain (`se-chain.csv`)

One earner, regular method, no church employee income, no optional methods, no Form 4137 or 8919 amounts. Schedule SE: 4a = profit × 0.9235 if positive; 6 = 4c; 7 = 184,500; 9 = 184,500 − social security wages, floored at zero; 10 = smaller of 6 and 9 × 0.124; 11 = line 6 × 0.029; 12 = 10 + 11; 13 = line 12 × 0.50. Form 8959: thresholds 200,000 single, 250,000 joint, 125,000 separate; 7 = (Medicare wages − threshold)⁺ × 0.009; 11 = (RRTA − threshold)⁺ × 0.009; 12 = 7 + 11; 16 = (threshold − Medicare wages)⁺; 17 = (line 13 − line 16)⁺; 18 = line 17 × 0.009.

## Sources (retrieved 2026-12-23/24 UTC)

| Document | URL | SHA-256 |
|---|---|---|
| Form 2441 (2026) | https://www.irs.gov/pub/irs-pdf/f2441.pdf | c2ce8c73aba7257f08716ea4345b47c1284fda17b05d77807b5ac7582447a360 |
| Instructions for Form 2441 (2026) | https://www.irs.gov/pub/irs-pdf/i2441.pdf | a0bc7b58bc41890c9b52dd73019cc9de0ae0519c8926c690d012b3557226781b |
| Form 8880 (2026) | https://www.irs.gov/pub/irs-pdf/f8880.pdf | a85be44f0743eb3c4df9cb7523b452553275fc6725e6cf9ad28b63c7354a4802 |
| Schedule SE (2026) | https://www.irs.gov/pub/irs-pdf/f1040sse.pdf | a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655 |
| Form 8959 (2026) | https://www.irs.gov/pub/irs-pdf/f8959.pdf | ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe |
