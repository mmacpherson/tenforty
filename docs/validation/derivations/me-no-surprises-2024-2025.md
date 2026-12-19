# Maine Form 1040ME: Schedule 1A line 1, Schedule 1S lines 2-3 and the age-65 standard deduction, 2024 and 2025

Evidence kind: **Independent derivation**. Derived 2026-12-18 from the
official documents listed below only, with no tenforty code or output. Before
any model ran, and before tenforty was run on these returns, the agent that
wrote the tests (Claude Opus 5.5) derived every figure by hand from the same
documents. Two models then worked separately and blind: DeepSeek-V4.1-Flash-1017
and GLM-5.3-Flash (cold-derive run `cold-me-me-nosurprise-20261218T211103Z`).

- DeepSeek agrees with the hand derivation on every line of all twelve
  case-years.
- GLM agrees on nine case-years and differs on 2024 E3, E4 and E5, the
  age-65 returns: it took the 2024 base standard deduction ($14,600 Single,
  $29,200 joint) without the age-65 additions. Settled for the hand figures,
  which DeepSeek also reached: the 2024 booklet's line 17 instruction is "enter
  the amount from federal Form 1040, line 12 or Form 1040-SR, line 12 for your
  filing status" (2024 booklet, printed p. 4), and federal line 12 for a filer
  born before January 2, 1960 is the IRS age-65 chart amount: $16,550 Single
  with one box, $32,300 married filing jointly with two (IRS 2024 Form 1040
  instructions, printed p. 34, "Standard Deduction Chart for People Who Were
  Born Before January 2, 1960, or Were Blind"). GLM's sandbox did not hold the
  IRS chart; DeepSeek recorded the same gap and took the federal line 12
  reading as primary. 36 M.R.S. 5124-C(1-A) makes the 2024 Maine standard
  deduction "equal to the federal standard deduction", which includes the
  additional amounts.
- DeepSeek also recorded that Schedule 1S line 3 subtracts only Railroad
  Retirement Board unemployment benefits, not ordinary unemployment, so E2
  subtracts only the $2,000 Maine refund. The hand derivation and GLM read it
  the same way.

## Sources

The cold-derive sandbox held these files (www.maine.gov answers automated
requests with 403; www3.maine.gov serves the same Maine Revenue Services
files):

| Document | URL | SHA-256 |
|---|---|---|
| 2024 Form 1040ME booklet | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_book_gen_instr.pdf | `d99862486f0b1fe6b23350dbb21ff955acdf73eacf4072e72bbe23d29d70d25d` |
| 2025 Form 1040ME booklet | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_gen_instr_w_cover_pg.pdf | `00f731e053a19cc464595fbf38d61e11daa1e3e5a7bed525708a12d9b426051d` |
| 2024 Form 1040ME | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_Form%201040ME_ff.pdf | `885c3844118482bbcf5b2024ea4a1b83ec30ac672f3dbae3c4d090ce54aea61d` |
| 2025 Form 1040ME | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040ME_fillable.pdf | `6692450e683dc565a1f6605ce76eebb9244cbee7f02151943f603391593be197` |
| 2024 Schedule 1A | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_Form%201040ME_Sch%201A_ff.pdf | `1b330ecf2cd11699093947c41a677484ee36d4fb29008cd727fc4e8e7aeb2518` |
| 2024 Schedule 1S | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_Form%201040ME_Sch%201S_ff.pdf | `8a9c75ac96532ea78694b6014904807426bcd0c5611d44b0fad1b016ae9938a5` |
| 2025 Schedule 1A | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_sch_1a_fillable_0.pdf | `f9d4b7c23768558f043aaadca26770e257cfcc94bbe4e41510d6b1c48c313235` |
| 2025 Schedule 1S | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_sch_1s_fillable.pdf | `f158b7ef00c8f1bc27c8c35a65d5478dd410804b30afb20f279e3a81d9e5ca0a` |
| 2024 Maine Income Tax Table | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_tax_tables_2.pdf | `089523494288becc803f21cb7c5c1a61abe9d44dbab92155ccf3976db309e1d4` |
| 2025 Maine Income Tax Table | https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_tax_tables.pdf | `c65c00399a99d92149ad6f558f6493660af2f5c97ea863970e699d1a74128b24` |

Used to settle the disagreement, outside the sandbox:

| Document | URL | SHA-256 |
|---|---|---|
| IRS 2024 Form 1040 instructions | https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf | `0ae53ed5020d69e6571d40cd7955b7735f44a28df483626d128628d2810e93d4` |

## Rules used

- Line 14 is federal AGI; line 15a is Schedule 1A line 12 (2025: line 11),
  line 15b Schedule 1S line 27; line 16 = 14 + 15a - 15b.
- Schedule 1A line 1: "Enter the income from municipal and state bonds, other
  than Maine, that is not included in your federal adjusted gross income
  (i.e., enter bond interest from City of New York but not Portland, Maine)."
- Schedule 1S line 2: "Enter the amount of any state or local income tax
  refund included on federal Form 1040 or 1040-SR, Schedule 1, line 1." Line
  3: "the taxable amount of social security benefits issued by the U.S.
  Government and railroad retirement benefits (tier 1 and tier 2) and
  unemployment and sick benefits issued by the U.S. Railroad Retirement Board."
- Line 17: 2024, federal Form 1040 line 12; 2025, the Maine Standard
  Deduction Chart (booklet printed p. 4: Single $17,000 with one box; married
  filing jointly $33,200 with two). Above the threshold, the Worksheet for
  Standard/Itemized Deductions, line 5 to four places.
- Line 18: line 13 × $5,000 (2024) or $5,150 (2025); one exemption Single,
  two joint.
- Line 20: the tax table below $100,000 (row quoted), the rate schedule at
  $100,000 and over. Whole dollars, 50 cents up.

## Figures

Every person is a full-year resident, not blind and not anyone's dependent,
with no dependents, pension, credit or other modification. Standard deduction
federally and in Maine.

| Case | Facts | Year | 15a | 15b | 16 | 17 | 18 | 19 | 20 |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|
| E1 | Single 40; wages $60,000; tax-exempt interest $2,000 ($1,500 New York City, $500 Portland, Maine) | 2024 | 1,500 | 0 | 61,500 | 14,600 | 5,000 | 41,900 | 2,584 |
| | | 2025 | 1,500 | 0 | 61,500 | 15,000 | 5,150 | 41,350 | 2,536 |
| E2 | Single 40; wages $60,000; unemployment $3,000; Maine refund $2,000; federal AGI $65,000 | 2024 | 0 | 2,000 | 63,000 | 14,600 | 5,000 | 43,400 | 2,686 |
| | | 2025 | 0 | 2,000 | 63,000 | 15,000 | 5,150 | 42,850 | 2,637 |
| E3 | Single 66; wages $60,000 | 2024 | 0 | 0 | 60,000 | 16,550 | 5,000 | 38,450 | 2,348 |
| | | 2025 | 0 | 0 | 60,000 | 17,000 | 5,150 | 37,850 | 2,300 |
| E4 | Joint, both 66; wages $90,000 | 2024 | 0 | 0 | 90,000 | 32,300 | 10,000 | 47,700 | 2,770 |
| | | 2025 | 0 | 0 | 90,000 | 33,200 | 10,300 | 46,500 | 2,700 |
| E5 | Single 66; wages $130,000 | 2024 | 0 | 0 | 130,000 | 9,301 | 5,000 | 115,699 | 7,779 |
| | | 2025 | 0 | 0 | 130,000 | 10,200 | 5,150 | 114,650 | 7,689 |
| E6 | Joint, both 60; wages $50,000; taxable Social Security $8,000; federal AGI $58,000 | 2024 | 0 | 8,000 | 50,000 | 29,200 | 10,000 | 10,800 | 629 |
| | | 2025 | 0 | 8,000 | 50,000 | 30,000 | 10,300 | 9,700 | 566 |

Hand arithmetic for the less obvious lines:

- E5 2024 worksheet: line 3 = 130,000 - 97,150 = 32,850; line 5 = 32,850 /
  75,000 = 0.4380; line 6 = 16,550; line 7 = 16,550 × 0.4380 = 7,248.90, so
  7,249; line 8 = 9,301. Line 19 = 130,000 - 9,301 - 5,000 = 115,699. Line 20
  (Single rate schedule, $61,600 or more): 3,911 + 7.15% × 54,099 = 3,911 +
  3,868.08 = 7,779.08, so 7,779.
- E5 2025: line 3 = 30,000; line 5 = 0.4000; line 6 = 17,000; line 7 = 6,800;
  line 8 = 10,200. Line 19 = 114,650. Line 20: 4,028 + 7.15% × 51,200 =
  4,028 + 3,660.80 = 7,688.80, so 7,689.
- Table rows (Single, or married filing jointly for E4 and E6): 2024 41,900-
  42,000 → 2,584; 43,400-43,500 → 2,686; 38,400-38,500 → 2,348; MFJ 47,700-
  47,800 → 2,770; MFJ 10,800-10,900 → 629. 2025 41,300-41,400 → 2,536;
  42,800-42,900 → 2,637; 37,800-37,900 → 2,300; MFJ 46,500-46,600 → 2,700;
  MFJ 9,700-9,800 → 566.

## tenforty inputs

`tests/me_no_surprises_test.py` enters these returns as: E1
`tax_exempt_interest=2_000` with `state_facts.ME(taxable_exempt_interest=1_500)`;
E2 `schedule_1_income=5_000` (refund and unemployment together, federal AGI
$65,000) with `taxable_other_income=3_000`; E3 to E5 the age-65 flags; E6
`schedule_1_income=8_000` with `taxable_other_income=0` (tenforty has no
separate taxable Social Security input, and the Social Security is carried in
the Schedule 1 aggregate, which reaches the same federal AGI of $58,000).
