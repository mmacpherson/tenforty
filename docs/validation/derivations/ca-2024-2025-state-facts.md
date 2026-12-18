# California Form 540, 2024 and 2025: Schedule CA entries from the shared state facts

Evidence kind: **Independent derivation.** Derived 2026-12-18 (UTC) from
official FTB and IRS documents only, with no repository access and no tax
software output. Two open-weight models ran it cold on the same task and
sources: DeepSeek V4.1 Flash 1017 (primary record) and GLM-5.3 Flash. Run id
`cold-ca-ca-facts-20261218T023849Z`. The verbatim task, source index and both
submissions are archived in
[`ca-2024-2025-state-facts/`](ca-2024-2025-state-facts/).

The cases pin `state_facts.CA(taxable_other_income=...)`,
`state_facts.CA(taxable_exempt_interest=...)` and `state_facts.CA(state_wages=...)`:
the Schedule CA (540) Part I entries each makes.

## Agreement and how the differences were settled

85 figures; 71 agree. All 14 differences are GLM errors visible in its own
figures, settled by rechecking each against the documents by hand:

- F1 (2024): GLM put 60,000 on line 14 and 3,000 on line 15, the two lines
  swapped; its own line 17 (60,000) is 63,000 less 3,000, as in DeepSeek.
- F2 (2025): GLM's line 19 is 109,200, but 120,800 less its own line 18
  (11,412) is 109,388. The rest of its F2 differences follow from that
  subtraction.
- F3 (2024): GLM put the 1,500 of Oregon bond interest into federal AGI. Form
  1040 line 2a interest is not in federal AGI; the Schedule CA instruction for
  line 2 puts it in column C: "Enter in column C the interest you identified as
  tax-exempt interest on your federal Form 1040 or 1040-SR, line 2a, and which
  you received from: ... Non-California state bonds." Both models reach line
  17 = 71,500 and the same tax.

## Hand check

Rules (Schedule CA (540) instructions 2024 and 2025, Part I):

- Section A line 6 and Section B line 7: "California excludes unemployment
  compensation from taxable income. Enter on line 7, column B the amount of
  unemployment compensation shown in column A."
- Section B line 1: "California does not tax the state income tax refund. Enter
  in column B the amount of state tax refund entered in column A."
- Section A line 1h: "Enter the amount of any employer HSA contribution from
  federal Form W-2 ... box 12, code W on line 1h, column C."
- Line 2: interest from California bonds stays exempt; non-California state
  and municipal bond interest goes in column C.

Standard deductions (booklet line 18): 2024 $5,540 single or separate, $11,080
joint or head of household; 2025 $11,412 joint or head of household. Exemption
credits: personal $149 (2024) and $153 (2025) per person; dependent $475
(2025). Tax: the published Tax Table rows (tests/fixtures/ca_tax_table/,
transcribed from the FTB Tax Table PDFs) at $100,000 or less, the 2025
Schedule Y above it.

| Case | Year | Status | Inputs | Col B | Col C | Line 17 | Line 19 | Line 31 | Line 32 | Line 64 |
| --- | --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| F1 | 2024 | Single | wages 60,000; unemployment 3,000 | 3,000 | 0 | 60,000 | 54,460 | 1,848 (row 54,451-54,550) | 149 | 1,699 |
| F2 | 2025 | MFJ | wages 120,000; CA refund 1,200; prize 800 | 1,200 | 0 | 120,800 | 109,388 | 3,633 (2,044.02 + 6% of 26,484) | 306 | 3,327 |
| F3 | 2024 | Single | wages 70,000; 1,500 Oregon and 500 California bond interest | 0 | 1,500 | 71,500 | 65,960 | 2,740 (row 65,951-66,050) | 149 | 2,591 |
| F4 | 2025 | HoH, 1 dependent | box 1 55,000; box 12 W 3,000; box 16 58,000 | 0 | 3,000 | 58,000 | 46,588 | 710 (row 46,551-46,650) | 628 | 82 |
| F5 | 2024 | MFS | wages 50,000; unemployment 2,000; 1,000 Los Angeles County bond interest | 2,000 | 0 | 50,000 | 44,460 | 1,248 (row 44,451-44,550) | 149 | 1,099 |

In tenforty inputs: F1 `schedule_1_income=3_000` with `taxable_other_income=0`;
F2 `schedule_1_income=2_000` with `taxable_other_income=800`; F3
`tax_exempt_interest=2_000` with `taxable_exempt_interest=1_500`; F4
`state_wages=58_000`; F5 `schedule_1_income=2_000`, `taxable_other_income=0`,
`tax_exempt_interest=1_000`, `taxable_exempt_interest=0`.
