# 2026 Form 1040 ordinary tax cases

Claude independently derived the 55 cases from IRS documents without
access to tenforty. The inputs are supplied line amounts. The cases test
arithmetic and the designated ordinary tax route, including both sides
of the $100,000 transition. They do not determine eligibility, elections,
deduction limits or routing.

On Form 1040 pages 1–2, line 11a subtracts line 10 from line 9. Line 11b
copies that amount. Add lines 12e, 12f, 13a and 13b for line 14. Subtract
that sum from line 11b and floor at zero for taxable income. Line 16 uses
the published Tax Table row or Tax Computation Worksheet below. Amounts
are unrounded except for the published table amounts.

Add Schedule 2 line 3 to line 16 for line 18. Subtract lines 19 and 20,
flooring at zero, then add Schedule 2 line 21 for total tax on line 24a.
Line 20 comes from Schedule 3 line 8. Only line 24c adds the supplied
Form 1062 amount on line 24b.

The binary64 test allows 1e-8 dollars. At $1 million the spacing is
below 1.2e-10 dollars. This covers the bracket products and additions
across seven bands and subsequent credit and tax arithmetic.

## Independent derivations and published table rows

- `z01_single_deductions_exceed_income` L11b < L14: L15 floored at 0. L16: Tax Table p.2 row at least 0 but less than 5, Single column: 0
- `z02_mfj_taxable_income_exactly_zero` L11b == L14 exactly; non-zero L12f and L13a. L16: Tax Table p.2 row at least 0 but less than 5, Married filing jointly column: 0
- `z03_hoh_negative_agi_with_L23` L11a negative (form prints no floor on 11a); L15 floored; L23 only. L16: Tax Table p.2 row at least 0 but less than 5, Head of a household column: 0
- `z04_mfs_zero_ti_with_L17_and_L24b` L15 0 but L17 and L24b non-zero. L16: Tax Table p.2 row at least 0 but less than 5, Married filing separately column: 0
- `b05_single_ti_3_bottom_row` bottom Tax Table row 0-5. L16: Tax Table p.2 row at least 0 but less than 5, Single column: 0
- `b06_mfs_ti_10_row_5_15` Tax Table row 5-15. L16: Tax Table p.2 row at least 5 but less than 15, Married filing separately column: 1
- `b07_hoh_ti_24_row_15_25` Tax Table row 15-25, upper edge. L16: Tax Table p.2 row at least 15 but less than 25, Head of a household column: 2
- `b08_mfj_ti_25_row_25_50` Tax Table row 25-50, lower edge inclusive. L16: Tax Table p.2 row at least 25 but less than 50, Married filing jointly column: 4
- `b09_qss_ti_1010_mfj_column` QSS uses MFJ column; 25-dollar rows. L16: Tax Table p.2 row at least 1,000 but less than 1,025, Married filing jointly column: 101
- `b10_single_ti_3000_row_width_change` first 50-dollar-wide row. L16: Tax Table p.3 row at least 3,000 but less than 3,050, Single column: 303
- `t11_single_12449_below_bracket_change` row below single 10%->12% change. L16: Tax Table p.4 row at least 12,400 but less than 12,450, Single column: 1,243
- `t12_single_12450_at_bracket_change` row at single 10%->12% change. L16: Tax Table p.4 row at least 12,450 but less than 12,500, Single column: 1,249
- `t13_mfs_50399_below_bracket_change` row below MFS 12%->22% change. L16: Tax Table p.8 row at least 50,350 but less than 50,400, Married filing separately column: 5,797
- `t14_mfs_50400_at_bracket_change` row at MFS 12%->22% change. L16: Tax Table p.8 row at least 50,400 but less than 50,450, Married filing separately column: 5,806
- `t15_mfj_24849_below_bracket_change` row below MFJ 10%->12% change. L16: Tax Table p.5 row at least 24,800 but less than 24,850, Married filing jointly column: 2,483
- `t16_mfj_24850_at_bracket_change` row at MFJ 10%->12% change. L16: Tax Table p.5 row at least 24,850 but less than 24,900, Married filing jointly column: 2,489
- `t17_hoh_17749_below_bracket_change` row below HOH 10%->12% change. L16: Tax Table p.4 row at least 17,700 but less than 17,750, Head of a household column: 1,773
- `t18_hoh_17750_at_bracket_change` row at HOH 10%->12% change. L16: Tax Table p.4 row at least 17,750 but less than 17,800, Head of a household column: 1,779
- `t19_hoh_67449_below_bracket_change` row below HOH 12%->22% change. L16: Tax Table p.10 row at least 67,400 but less than 67,450, Head of a household column: 7,737
- `t20_hoh_67450_at_bracket_change` row at HOH 12%->22% change. L16: Tax Table p.10 row at least 67,450 but less than 67,500, Head of a household column: 7,746
- `t21_qss_25300_published_example_row` row of the Tax Table's own MFJ worked example (p.2: $25,300 -> $2,543). L16: Tax Table p.5 row at least 25,300 but less than 25,350, Married filing jointly column: 2,543
- `f22_single_12f_13a_sch3_credit` full chain; L12f and L13a non-zero; L21 < L18. L16: Tax Table p.9 row at least 62,400 but less than 62,450, Single column: 8,446
- `f23_mfj_credits_less_than_tax` L21 < L18. L16: Tax Table p.9 row at least 60,000 but less than 60,050, Married filing jointly column: 6,707
- `f24_hoh_credits_exceed_tax_with_L23` L21 > L18: L22 floored at 0; L23 still added. L16: Tax Table p.7 row at least 45,000 but less than 45,050, Head of a household column: 5,049
- `f25_mfs_L17_and_L23` non-zero L17 and L23. L16: Tax Table p.7 row at least 40,000 but less than 40,050, Married filing separately column: 4,555
- `f26_single_13b_and_L24b` non-zero L13b; L24b differs from L24a. L16: Tax Table p.11 row at least 75,000 but less than 75,050, Single column: 11,218
- `f27_qss_13a_13b_credit` QSS Tax Table; L13a and L13b. L16: Tax Table p.6 row at least 30,000 but less than 30,050, Married filing jointly column: 3,107
- `f28_mfj_credits_equal_tax` L21 == L18: L22 exactly 0. L16: Tax Table p.6 row at least 38,000 but less than 38,050, Married filing jointly column: 4,067
- `s29_single_99999_table` seam: last Tax Table row. L16: Tax Table p.13 row at least 99,950 but less than 100,000, Single column: 16,707
- `s30_single_100000_worksheet` seam: exactly 100,000 uses worksheet. L16: TCW p.14 Section A row 'At least $100,000 but not over $105,700': 100,000.00 x 0.22 = 22,000.00 - 5,288.00 = 16,712.00
- `s31_single_100001_worksheet` seam: just above. L16: TCW p.14 Section A row 'At least $100,000 but not over $105,700': 100,001.00 x 0.22 = 22,000.22 - 5,288.00 = 16,712.22
- `s32_mfj_99999_table` seam: last Tax Table row. L16: Tax Table p.13 row at least 99,950 but less than 100,000, Married filing jointly column: 11,501
- `s33_mfj_100000_worksheet` seam: exactly 100,000 uses worksheet. L16: TCW p.14 Section B row 'At least $100,000 but not over $100,800': 100,000.00 x 0.12 = 12,000.00 - 496.00 = 11,504.00
- `s34_mfj_100001_worksheet` seam: just above. L16: TCW p.14 Section B row 'At least $100,000 but not over $100,800': 100,001.00 x 0.12 = 12,000.12 - 496.00 = 11,504.12
- `s35_hoh_99999_table` seam: last Tax Table row. L16: Tax Table p.13 row at least 99,950 but less than 100,000, Head of a household column: 14,896
- `s36_hoh_100000_worksheet` seam: exactly 100,000 uses worksheet. L16: TCW p.15 Section D row 'At least $100,000 but not over $105,700': 100,000.00 x 0.22 = 22,000.00 - 7,099.00 = 14,901.00
- `s37_hoh_100001_worksheet` seam: just above. L16: TCW p.15 Section D row 'At least $100,000 but not over $105,700': 100,001.00 x 0.22 = 22,000.22 - 7,099.00 = 14,901.22
- `w38_single_105700_22pct_top` worksheet 22% band, upper edge inclusive. L16: TCW p.14 Section A row 'At least $100,000 but not over $105,700': 105,700.00 x 0.22 = 23,254.00 - 5,288.00 = 17,966.00
- `w39_single_105701_24pct` worksheet 24% band, just over. L16: TCW p.14 Section A row 'Over $105,700 but not over $201,775': 105,701.00 x 0.24 = 25,368.24 - 7,402.00 = 17,966.24
- `w40_single_150000_credits_equal_tax` 24% band; L17 non-zero; L21 == L18. L16: TCW p.14 Section A row 'Over $105,700 but not over $201,775': 150,000.00 x 0.24 = 36,000.00 - 7,402.00 = 28,598.00
- `w41_single_230000_32pct` worksheet 32% band. L16: TCW p.14 Section A row 'Over $201,775 but not over $256,225': 230,000.00 x 0.32 = 73,600.00 - 23,544.00 = 50,056.00
- `w42_single_400000_35pct_L23_L24b` 35% band; L23 and L24b. L16: TCW p.14 Section A row 'Over $256,225 but not over $640,600': 400,000.00 x 0.35 = 140,000.00 - 31,230.75 = 108,769.25
- `w43_single_700000_37pct` worksheet 37% band. L16: TCW p.14 Section A row 'Over $640,600': 700,000.00 x 0.37 = 259,000.00 - 44,042.75 = 214,957.25
- `w44_mfj_100800_12pct_top` MFJ 12% band upper edge. L16: TCW p.14 Section B row 'At least $100,000 but not over $100,800': 100,800.00 x 0.12 = 12,096.00 - 496.00 = 11,600.00
- `w45_mfj_150000_22pct_12f` 22% band; non-zero L12f; L21 < L18. L16: TCW p.14 Section B row 'Over $100,800 but not over $211,400': 150,000.00 x 0.22 = 33,000.00 - 10,576.00 = 22,424.00
- `w46_mfj_300000_24pct` 24% band. L16: TCW p.14 Section B row 'Over $211,400 but not over $403,550': 300,000.00 x 0.24 = 72,000.00 - 14,804.00 = 57,196.00
- `w47_mfj_450000_32pct_L17_L23` 32% band; L17, L20, L23. L16: TCW p.14 Section B row 'Over $403,550 but not over $512,450': 450,000.00 x 0.32 = 144,000.00 - 47,088.00 = 96,912.00
- `w48_mfj_600000_35pct` 35% band; cents from subtraction amount. L16: TCW p.14 Section B row 'Over $512,450 but not over $768,700': 600,000.00 x 0.35 = 210,000.00 - 62,461.50 = 147,538.50
- `w49_mfj_900000_37pct` 37% band. L16: TCW p.14 Section B row 'Over $768,700': 900,000.00 x 0.37 = 333,000.00 - 77,835.50 = 255,164.50
- `w50_mfs_384350_35pct_top` MFS 35% band upper edge (MFS-specific top). L16: TCW p.14 Section C row 'Over $256,225 but not over $384,350': 384,350.00 x 0.35 = 134,522.50 - 31,230.75 = 103,291.75
- `w51_mfs_384351_37pct` MFS 37% band just over. L16: TCW p.14 Section C row 'Over $384,350': 384,351.00 x 0.37 = 142,209.87 - 38,917.75 = 103,292.12
- `w52_hoh_123456_24pct_cents_L24b` 24% band, product has cents; credits; L24b. L16: TCW p.15 Section D row 'Over $105,700 but not over $201,750': 123,456.00 x 0.24 = 29,629.44 - 9,213.00 = 20,416.44
- `w53_hoh_201751_32pct` HOH 32% band just over 201,750. L16: TCW p.15 Section D row 'Over $201,750 but not over $256,200': 201,751.00 x 0.32 = 64,560.32 - 25,353.00 = 39,207.32
- `w54_hoh_700000_37pct` HOH 37% band. L16: TCW p.15 Section D row 'Over $640,600': 700,000.00 x 0.37 = 259,000.00 - 45,851.00 = 213,149.00
- `w55_qss_250000_24pct` QSS uses Section B. L16: TCW p.14 Section B row 'Over $211,400 but not over $403,550': 250,000.00 x 0.24 = 60,000.00 - 14,804.00 = 45,196.00

## Sources

All were retrieved 2026-12-24 at about 00:20Z UTC and read with `pdftotext -layout`.

| Source | URL | SHA-256 |
|---|---|---|
| Form 1040 (2026) | https://www.irs.gov/pub/irs-pdf/f1040.pdf | b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef |
| Publication 1040 (2026) | https://www.irs.gov/pub/irs-pdf/p1040.pdf | c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9 |
| Schedule 2 (2026) | https://www.irs.gov/pub/irs-pdf/f1040s2.pdf | f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88 |
| Schedule 3 (2026) | https://www.irs.gov/pub/irs-pdf/f1040s3.pdf | 86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c |
