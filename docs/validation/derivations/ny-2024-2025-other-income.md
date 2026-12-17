# New York IT-201, 2024 and 2025: Schedule 1 other income that New York exempts

Evidence kind: **Independent derivation.** Derived 2026-12-16 from official NYS
Department of Taxation and Finance documents only (IT-201-I 2024 and 2025, the
NYS tax table pages), with no repository access and no tax software output.
Two open-weight models ran it cold (DeepSeek-V4.1-Flash-1017 and
GLM-5.3-Flash); the run was interrupted before its comparison step, so GLM
left no notes.md. The task, source index and submissions are archived in
[`ny-2024-2025-other-income/`](ny-2024-2025-other-income/). Both submissions
give the same primary figures for every line of every case, and the conductor
(Claude Opus 5.5) recomputed each case by hand and checked the table rows
against `tests/fixtures/ny_tax_table/`.

| Case | Year | Status | Inputs | Line 19 | Subtraction | Line 33 | Line 38 | Line 40 | Line 46 | Method |
| --- | --- | --- | --- | ---: | --- | ---: | ---: | ---: | ---: | --- |
| H1 | 2025 | Single | wages 40,000; taxable Social Security 6,000 | 46,000 | line 27: 6,000 | 40,000 | 32,000 | 0 | 1,597 | Table row 32,000-32,050, Single |
| H2 | 2024 | MFJ | wages 120,000; NYS refund 2,500 (Schedule 1 line 1); gambling winnings 4,000 | 126,500 | line 25: 2,500 | 124,000 | 107,950 | 0 | 5,713 | Worksheet 1 |
| H3 | 2024 | Single | wages 18,500; NYS refund 2,000 | 20,500 | line 25: 2,000 | 18,500 | 10,500 | 40 | 391 | Table row 10,500-10,550 (431), less household credit |

H2, worksheet 1 (IT-201-I 2024 p. 34): line 3 = 107,950 x 5.5% = 5,937.25;
line 4 = 1,202 + 5.5% x 80,050 = 5,604.75; line 5 = 332.50; line 7 = 16,350 /
50,000 = 0.3270; line 8 = 108.7275; line 9 = 5,713.4775, so 5,713. Rounding
every worksheet money line instead gives 5,605 + 109 = 5,714, the permitted
alternative recorded for N7.

H3 is the household credit check: Table 1 uses federal AGI (IT-201-I note 1),
20,500, the $40 row (over 20,000, not over 25,000). New York AGI of 18,500
would have given $45.

In tenforty these are `schedule_1_income` (6,000; 6,500; 2,000) with
`state_facts.NY(taxable_other_income=...)` of 0, 4,000 and 0. The graph puts
the exempt part on line 31 rather than lines 25 and 27; lines 32 and 33 and
the tax are the same.
