# Ohio Schedule of Adjustments and Schedule of Credits readings, 2024 and 2025

Evidence kind: **Independent derivation**. DeepSeek-V4.1-Flash-1017 and
GLM-5.3-Flash, separately, in sandboxes holding only the official documents
below and the scenarios, with no repository and no tenforty output
(`cold-derive`, run `cold-oh-oh-no-surprises-2-20261218T190212Z`,
2026-12-18). They agree on 252 of 288 figures. Each adopted figure was then
rechecked by hand from the booklets before tenforty was run; the hand values
equal DeepSeek's in every cell. Reviewer: Claude Opus 5.5.

The scenarios are in [task.md](oh-no-surprises-2024-2025/task.md); both
submissions are archived beside it. An earlier run the same day
(`cold-oh-oh-no-surprises-20261218T183403Z`) had only the IRS instructions
because the Ohio documents were missing from the corpus; it is not evidence
and is not used.

## Figures adopted

Inputs in tenforty terms: Social Security, refunds, unemployment and pensions
go in `schedule_1_income`, with the Ohio part as `taxable_other_income`.

| Case | Year | federal_agi | federal_eic | line_2a | line_2b | ohio_agi | exemption_amount | income_tax_base | line_7 | line_8c | magi_less_exemptions | credits_line_2 | credits_line_4 | credits_line_9 | credits_line_11 | credits_line_12 | credits_line_13 | line_9 | line_10 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| N1 | 2024 | 61000 | 0 | 0 | 11000 | 50000 | 2150 | 47850 | 47850 | 960 | 47850 | 0 | 0 | 0 | 960 | 0 | 0 | 0 | 960 |
| N1 | 2025 | 61000 | 0 | 0 | 11000 | 50000 | 2150 | 47850 | 47850 | 942 | 47850 | 0 | 0 | 0 | 942 | 0 | 0 | 0 | 942 |
| N2 | 2024 | 60000 | 0 | 3000 | 0 | 63000 | 2150 | 60850 | 60850 | 1318 | 60850 | 0 | 0 | 0 | 1318 | 0 | 0 | 0 | 1318 |
| N2 | 2025 | 60000 | 0 | 3000 | 0 | 63000 | 2150 | 60850 | 60850 | 1299 | 60850 | 0 | 0 | 0 | 1299 | 0 | 0 | 0 | 1299 |
| N3 | 2024 | 49000 | 0 | 0 | 0 | 49000 | 4300 | 44700 | 44700 | 874 | 44700 | 0 | 0 | 0 | 874 | 131 | 0 | 131 | 743 |
| N3 | 2025 | 49000 | 0 | 0 | 0 | 49000 | 4300 | 44700 | 44700 | 855 | 44700 | 0 | 0 | 0 | 855 | 128 | 0 | 128 | 727 |
| N4 | 2024 | 45000 | 649 | 0 | 0 | 45000 | 4300 | 40700 | 40700 | 764 | 40700 | 0 | 0 | 0 | 764 | 0 | 195 | 195 | 569 |
| N4 | 2025 | 45000 | 864 | 0 | 0 | 45000 | 4300 | 40700 | 40700 | 745 | 40700 | 0 | 0 | 0 | 745 | 0 | 259 | 259 | 486 |
| N5 | 2024 | 45000 | 4590 | 0 | 0 | 45000 | 10750 | 34250 | 34250 | 586 | 34250 | 0 | 0 | 0 | 586 | 88 | 1377 | 1465 | 0 |
| N5 | 2025 | 45000 | 4981 | 0 | 0 | 45000 | 10750 | 34250 | 34250 | 568 | 34250 | 0 | 0 | 0 | 568 | 85 | 1494 | 1579 | 0 |
| N6 | 2024 | 40000 | 0 | 0 | 0 | 40000 | 2400 | 37600 | 37600 | 678 | 37600 | 200 | 50 | 0 | 428 | 0 | 0 | 250 | 428 |
| N6 | 2025 | 40000 | 0 | 0 | 0 | 40000 | 2400 | 37600 | 37600 | 660 | 37600 | 200 | 50 | 0 | 410 | 0 | 0 | 250 | 410 |
| N7 | 2024 | 86000 | 0 | 0 | 30000 | 56000 | 4300 | 51700 | 51700 | 1066 | 51700 | 200 | 50 | 0 | 816 | 82 | 0 | 332 | 734 |
| N7 | 2025 | 86000 | 0 | 0 | 30000 | 56000 | 4300 | 51700 | 51700 | 1047 | 51700 | 200 | 50 | 0 | 797 | 80 | 0 | 330 | 717 |
| N8 | 2024 | 29000 | 0 | 0 | 0 | 29000 | 2400 | 26600 | 26600 | 376 | 26600 | 80 | 0 | 20 | 276 | 0 | 0 | 100 | 276 |
| N8 | 2025 | 29000 | 0 | 0 | 0 | 29000 | 2400 | 26600 | 26600 | 357 | 26600 | 80 | 0 | 20 | 257 | 0 | 0 | 100 | 257 |

## Hand check

Tax schedule (2024 booklet p. 18, 2025 booklet p. 18): 0% to $26,050; then
$360.69 (2024) or $342 (2025) plus 2.75% of the excess over $26,050.
Exemption (p. 17): $2,400 at MAGI up to $40,000, $2,150 to $80,000.
Whole dollars, half up (booklet p. 8, "Round numbers to the nearest dollar";
ties up under R.C. 5703.055, as recorded in
[OH-2024-2025.md](../state-fixtures/OH-2024-2025.md)).

- N1: 61,000 less refund 2,000 (Schedule of Adjustments line 15) and Social
  Security 9,000 (line 16) = 50,000; less 2,150 = 47,850; 21,800 x 2.75% =
  599.50; 2024 960.19 -> 960; 2025 941.50 -> 942.
- N2: 60,000 plus 3,000 California bond interest (line 1; Ohio bonds stay
  exempt) = 63,000; base 60,850; 957.00; 2024 1,317.69 -> 1,318; 2025 1,299.
- N3: 49,000 (unemployment stays in Ohio AGI); 2 x 2,150; base 44,700;
  512.875; 2024 873.565 -> 874, 2025 854.875 -> 855; joint credit 15%
  (MAGI less exemptions 25,001-50,000) 131.1 -> 131 and 128.25 -> 128;
  line 10 743 and 727.
- N4: base 45,000 - 4,300 = 40,700; 402.875; 2024 764, 2025 745. Federal EIC,
  one child, Head of household, from the EIC table (income 45,000-45,050):
  2024 $649, 2025 $864 (formula check: 4,213 - 15.98% x (45,025 - 22,720) =
  648.66; 4,328 - 15.98% x (45,025 - 23,350) = 864.34). Ohio EIC 30%: 194.7 ->
  195 and 259.2 -> 259; line 10 569 and 486.
- N5: 5 x 2,150 = 10,750; base 34,250; 225.50; 2024 586.19 -> 586, 2025
  567.50 -> 568; joint 15%: 88 and 85; federal EIC three children, joint:
  2024 $4,590, 2025 $4,981; Ohio EIC 1,377 and 1,494 exceed the rest: line 10 0.
- N6: 40,000; exemption 2,400; base 37,600; 317.625; 2024 678, 2025 660;
  retirement income credit 200 (Table 2, $8,001 or more), senior 50;
  line 10 428 and 410.
- N7: 86,000 less Social Security 30,000 = 56,000; 4,300; base 51,700;
  705.375; 2024 1,066, 2025 1,047; retirement 200, senior 50 (per return);
  line 11 816 and 797; joint 10%: 81.6 -> 82 and 79.7 -> 80; line 10 734 and
  717.
- N8: 29,000; 2,400; base 26,600; 15.125; 2024 375.815 -> 376, 2025 357.125
  -> 357; retirement credit 80 (Table 2, $3,001-$5,000), exemption credit 20
  (MAGI less exemptions under $30,000); line 10 276 and 257.

## Disagreements and how each was settled

- **N1, GLM**: GLM put the 2,000 state refund on line 2a as an addition. The
  Schedule of Adjustments lists "Taxable refunds, credits, or offsets of state
  and local income taxes (federal 1040, Schedule 1, line 1)" under
  *Deductions* (line 15, both years). DeepSeek adopted.
- **N2, GLM**: GLM's own line 2a (3,000) and line 5 (60,850) agree with
  DeepSeek, but its line 8a (1,235 / 1,217) is the tax on 57,850: an
  arithmetic slip. DeepSeek adopted.
- **N3, GLM**: GLM truncated 873.565 and 854.875. The booklet says round to
  the nearest dollar. DeepSeek adopted.
- **N7, GLM**: GLM read "dividends and distributions" in the qualifying-income
  rule as excluding pension and IRA distributions and gave no joint filing
  credit; it lists the credit as its alternate and flags the point as
  unsettled. DeepSeek counted them. The statute pairs "dividends and
  distributions" with the other investment items (R.C. 5747.05(E)), and the
  reviewed joint-credit derivation
  ([oh-joint-filing-credit-2024-2025.md](oh-joint-filing-credit-2024-2025.md))
  reads retirement distributions as qualifying income. In tenforty this is
  the filer's answer to `spouses_both_have_qualifying_income`; the test
  passes True, so the credit follows from the fact, not from this reading.
- **Ties**: both models flag N1 and N5 2025 (941.50, 567.50); half up, as
  above. N5's line 10 is 0 either way.

## Sources

| file | url | sha256 |
|---|---|---|
| 123ef745-1040-bundle-original-fi.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/1040-bundle-original-fi.pdf | 123ef74533bb449f6ffdd050ebbbd0ec86ddc52940e69cc911f1f6f819f371af |
| e87bcf67-it1040-booklet.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/it1040-booklet.pdf | e87bcf677747e7b304218f1d107b8d54389acb00851727bd0d8e487d80e0f9fb |
| 4e6432e2-1040-bundle-original-fi.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/1040-bundle-original-fi.pdf | 4e6432e23df3bf181a8e9d7ee5d5bb7e2e96a6a21dd65fa39c625fb8a7e2f57c |
| 931b21e7-it1040-booklet.pdf | https://dam.assets.ohio.gov/image/upload/v1767095693/tax.ohio.gov/forms/ohio_individual/individual/2025/it1040-booklet.pdf | 931b21e7484ba96e561cf2346d8a7d2a8005bd990724b5903c9a90acede5f50e |
| 08f6d73d-scheduleofcredits.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/scheduleofcredits.pdf | 08f6d73dec07264ffb827c5b0b11d6a4a090bee9989c2b957f3f2a78c60338de |
| e498ebdd-scheduleofcredits.pdf | https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/scheduleofcredits.pdf | e498ebdd18547bd3b27c21f40bd33101babcf4d7b05ccc1fb876b57c09d862a7 |
| 0ae53ed5-i1040gi--2024.pdf | https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf | 0ae53ed5020d69e6571d40cd7955b7735f44a28df483626d128628d2810e93d4 |
| 482e9c48-i1040gi--2025.pdf | https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf | 482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a |
