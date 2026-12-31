# State facts and reported assumptions

Some state rules depend on facts the general inputs don't carry. Ohio's joint
filing credit, for example, depends on whether *each* spouse has qualifying
income, but `w2_income` is a household total. `state_facts` lets you supply such
facts explicitly, without a new top-level argument for every state rule.

```python
import tenforty
from tenforty.state_facts import OH

tenforty.evaluate_return(
    year=2024,
    state="OH",
    filing_status="Married/Joint",
    w2_income=90_000,
    backend="graph",
    state_facts=OH(spouses_both_have_qualifying_income=False),
)
```

Each state with graph facts has a page saying what its results mean, which
facts it requires and how it differs from OTS: [Arizona](states/AZ.md),
[California](states/CA.md), [Illinois](states/IL.md), [Indiana](states/IN.md),
[Maine](states/ME.md), [Massachusetts](states/MA.md), [Michigan](states/MI.md),
[Mississippi](states/MS.md), [New Jersey](states/NJ.md), [New York](states/NY.md),
[North Carolina](states/NC.md), [Ohio](states/OH.md), [Oregon](states/OR.md),
[Pennsylvania](states/PA.md), [Virginia](states/VA.md).

The opt-in [Iowa 2025](states/IA.md) estimate requires both December 31 codes,
even for a zero local rate. For example, use `state_facts.IA(county=77, district=1737)`
for Des Moines in Polk County.

[Georgia 2025](states/GA.md) requires explicit opt-in.

## Facts a return cannot compute without

Where no default would be right, a graph return raises `UnsupportedInputError`
naming the fact, instead of guessing. Even a wages-only return needs one in
these cases:

- every Indiana return: `state_facts.IN(county_code=...)`;
- a Married/Joint return in Ohio, `state_facts.OH(spouses_both_have_qualifying_income=...)`;
  Virginia, `state_facts.VA(spouse_virginia_adjusted_gross_income=...)`; or
  Mississippi,
  `state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)`;
- a Married/Sep return in North Carolina:
  `state_facts.NC(spouse_claims_itemized_deductions=...)`;
- a Widow(er) return in Mississippi: `state_facts.MS(head_of_family_eligible=...)`.

Other facts become required only with a particular input, such as
`taxable_exempt_interest` when `tax_exempt_interest` is nonzero; the table
below marks each one **Required**.

## What exists

`tenforty.state_facts.available(state, year)` lists the facts for a return, as
`FactDescriptor`s. Each descriptor gives:

- the fact's name and value type;
- the filing statuses and years it applies to;
- whether it has a default convention;
- which backends honour it (a capability, not whether that backend is
  installed), and `supported_values`: per backend, the values it computes
  today (`None` for all), with `pending` naming the work for the rest.
  `computes(backend, value)` and `engines_computing(value)` answer directly,
  and an error suggests another backend only if it computes the value you
  passed;
- which backends require it, restricted to `required_statuses` when present;
- silent documented `baselines` by filing status (distinct from assumptions);
- its source.

An unknown state or year raises `ValueError`. A known return with no facts
gives `()`.

| Model | Field | Applies to | Graph | OTS |
|---|---|---|---|---|
| `MS` | `spouse_claims_itemized_deductions` | Married/Sep, 2024–2025 | Optional; True if the spouse itemizes on the MS return, which makes this return itemize even below the standard deduction; False forces the standard deduction (Form 80-100 instructions, Deductions); absent, the larger is taken and `ms.itemized_deductions.separate_spouse_consistent` is reported | Not taken |
| `MS` | `taxpayer_adjusted_gross_income`, `spouse_adjusted_gross_income` | Married/Joint, 2024–2025 | **Both required**; actual line-13 whole-dollar columns | No MS program |
| `MS` | `head_of_family_eligible` | Head_of_House / Widow(er), 2024–2025 | HoH: optional resident-dependent baseline True; QSS: **required**. False selects MS Single | No MS program |
| `MS` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' and their subdivisions' obligations, added to Form 80-105 line 43; 0 allowed; at most `tax_exempt_interest` | No MS program |
| `MS` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; whole dollars, the part Form 80-105 lines 45 to 48 tax; 0 allowed, at most a positive `schedule_1_income`; Social Security and retirement income are exempt in total | No MS program |
| `MS` | `itemized_deductions` | All statuses, 2024–2025 | **Required when federal itemized expenses are present**; Form 80-108 Schedule A line 8 (no state income tax); line 14 takes the larger of it and the standard deduction | No MS program |
| `MS` | `state_wages` | All statuses, 2024–2025 | Optional; W-2 box 16 replaces `w2_income` on line 38; absent with wages, reported as `ms.form_80105.line_38.federal_wages` | No MS program |
| `AZ` | `spouse_claims_itemized_deductions` | Married/Sep, 2024–2025 | Optional; True if the spouse itemizes on the AZ return, which makes this return itemize even below the standard deduction; False forces the standard deduction (Form 140 instructions p. 5, Box 6); absent, the larger is taken and `az.itemized_deductions.separate_spouse_consistent` is reported | Not taken |
| `AZ` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' municipal bonds, added on Form 140 line 15; 0 allowed; at most `tax_exempt_interest` | Not taken |
| `AZ` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Arizona-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest (taxable Social Security, line 30) is subtracted | Not taken; `schedule_1_income` is taxed in full |
| `AZ` | `itemized_deductions` | All statuses, 2024–2025 | **Required when federal itemized expenses are present**; prepared Form 140 line 43 itemized amount; the larger of it and the standard deduction is taken | Not taken |
| `AZ` | `post_2011_long_term_capital_gains` | All statuses, 2024–2025 | Optional; line 5 of the Form 140 worksheet for gains on assets acquired after 2011, 25% subtracted on line 24; absent with a gain, reported as `az.long_term_gain.acquired_before_2012` | Not taken |
| `CA` | `spouse_claims_itemized_deductions` | Married/Sep, 2024–2025 | Optional; True if the spouse itemizes on the CA return, which makes this return itemize even below the standard deduction; False forces the standard deduction (booklet line 18); absent, the larger is taken and `ca.itemized_deductions.separate_spouse_consistent` is reported | Not taken |
| `CA` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' obligations, added on Schedule CA (540) Part I line 2, column C; 0 allowed; at most `tax_exempt_interest` | Not taken |
| `CA` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the California-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest (state tax refunds, unemployment, California lottery winnings, Social Security) is subtracted in Schedule CA column B | Not taken; `schedule_1_income` is taxed in full |
| `CA` | `state_wages` | All statuses, 2024–2025 | Optional; W-2 box 16, all W-2s; box 16 less `w2_income` is a Schedule CA line 1 adjustment (health savings account contributions); absent with wages, reported as `ca.schedule_ca.line_1.federal_wages` | Not taken; reported the same way |
| `CA` | `itemized_deductions` | All statuses, 2024–2025 | Prepared Schedule CA (540) Part II line 29; **required when federal itemized expenses are present**, under either federal election; see below | Not taken |
| `CA` | `income_subtractions`, `income_additions` | All statuses, 2024–2025 | Optional, signed; Schedule CA (540) Part I line 27 column B and column C less what tenforty enters from `taxable_exempt_interest`, `taxable_other_income` and `state_wages`; a negative total moves to the other line (see below) | Not taken |
| `CA` | `alternative_minimum_tax` | All statuses, 2024–2025 | Form 540 line 61, Schedule P (540) line 26; **required when `incentive_stock_option_gains` is nonzero**; absent on a California itemizer, reported as `ca.schedule_p.alternative_minimum_tax_not_computed` | Not taken |
| `IL` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part Illinois taxes, usually all of it: line 2 adds back all federally tax-exempt interest, Illinois bonds included, and Schedule M lines 34-35 subtract only the listed exempt obligations; 0 allowed; at most `tax_exempt_interest` | No IL program |
| `IL` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Illinois-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest (taxable Social Security, qualified retirement income, state income tax refunds) is subtracted on IL-1040 lines 5-7 | No IL program |
| `IL` | `other_subtractions` | All statuses, 2024–2025 | Optional; IL-1040 line 7 **less** what tenforty subtracts itself from the two facts above; supplying it ends `il.schedule_m.line_22.us_obligation_interest_taxed`; an overlap is reported as `il.schedule_m.line_42.net_of_entered_amounts` | No IL program |
| `IL` | `property_tax_paid`, `k12_education_expenses` | All statuses, 2024–2025 | Optional; Schedule ICR lines 4a less 4e and 7a: 5% of property tax, and 25% of K-12 expenses over $250 up to $750, nonrefundable, none above the federal AGI limit; absent, reported where the credit could apply | No IL program |
| `IN` | `county_code` | All statuses, 2024–2025 | **Required**; the CT-40 chart code (1-92) of the county where the primary filer lived on January 1, or 0 outside Indiana; line 9 county tax enters `state_total_tax`; a spouse in another county is not supported | No IN program |
| `IN` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Indiana-taxable part, 0 allowed, at most a positive `schedule_1_income`; the rest is deducted on Schedule 2 (lines 3, 5, 6 and 10) | No IN program |
| `IN` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; other states' obligations acquired after 2011, added back on Schedule 1 line 3; 0 allowed; at most `tax_exempt_interest` | No IN program |
| `IN` | `rent_paid`, `property_tax_paid` | All statuses, 2024–2025 | Optional; Schedule 2 lines 1 and 2, the lesser of each and $3,000 / $2,500 (halved MFS); absent both, reported as `in.schedule_2.lines_1_2.housing_deductions_not_claimed` | No IN program |
| `IN` | `additional_exemption_children`, `first_time_additional_exemption_children` | All statuses, 2024–2025 | **Required when `num_dependents` is nonzero**; Schedule 3 line 3 children ($1,500 each, doubled the first year) | No IN program |
| `MA` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' obligations, 5.0% interest income on Schedule B; at most `tax_exempt_interest` | Not taken |
| `MA` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Massachusetts-taxable part, 0 allowed, on Form 1 line 9; at most a positive `schedule_1_income` | Not taken; `schedule_1_income` is ignored |
| `MA` | `state_wages` | All statuses, 2024–2025 | Optional; W-2 box 16, replacing `w2_income` on Form 1 line 3; absent with wages, reported as `ma.form_1.line_3.federal_wages` | Not taken; reported the same way |
| `MA` | `rent_paid` | All statuses, 2024–2025 | Optional; rent for a Massachusetts principal residence, line 14a; half, up to $4,000 ($2,000 MFS), is deducted; absent, reported as `ma.form_1.line_14.rental_deduction_not_claimed` | Not taken; reported the same way |
| `MA` | `charitable_deduction` | All statuses, 2024–2025 | Optional; Schedule Y line 9c, allowed without itemizing; absent on a return with federal itemized amounts, reported as `ma.form_1.schedule_y_line_9c.not_claimed` | Not taken; reported the same way |
| `ME` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' and their municipalities' bonds, added on Schedule 1A line 1; 0 allowed; at most `tax_exempt_interest` | No ME program |
| `ME` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Maine-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest (state income tax refunds, Social Security and railroad benefits) is subtracted on Schedule 1S | No ME program |
| `ME` | `public_employee_414h_contributions` | All statuses, 2024–2025 | Optional; MainePERS contributions from a Maine W-2, added on Schedule 1A line 3; absent on a return with wages, reported as `me.schedule_1a.line_3.no_mainepers_contributions` | No ME program |
| `MI` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' bonds, added on Schedule 1 line 1; 0 allowed; at most `tax_exempt_interest` | No MI program |
| `MI` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Michigan-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest (taxable Social Security, Michigan refunds, retirement benefits) is subtracted on MI-1040 line 13 | No MI program |
| `MI` | `subtractions` | All statuses, 2024–2025 | Schedule 1 line 31 **less** the exempt part of `schedule_1_income` tenforty subtracts itself; **required when an age-65 flag is set**, otherwise optional (0 when absent); supplying it ends `mi.schedule_1.line_10.us_obligation_interest_taxed`; an overlap is reported as `mi.schedule_1.line_31.net_of_entered_amounts` | No MI program |
| `NJ` | `property_tax_deduction`, `medical_expense_deduction` | All statuses, 2024–2025 | Optional prepared NJ-1040 lines 41 and 31; **both required** when federal itemized expenses are present; line 41 at most $15,000 | Not taken |
| `NJ` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' obligations, added to NJ-1040 line 16a, the rest is line 16b; at most `tax_exempt_interest` | Not taken |
| `NJ` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the NJ-taxable part (unemployment is exempt), added to NJ-1040 line 26; at most a positive `schedule_1_income` | Not taken |
| `NJ` | `state_wages` | All statuses, 2024–2025 | Optional; W-2 box 16, replacing `w2_income` on NJ-1040 line 15; absent with wages, reported as `nj.nj_1040.line_15.federal_wages` | Not taken |
| `NJ` | `filer_62_or_older`, `spouse_62_or_older` | All statuses (spouse: Married/Joint), 2024–2025 | **Required when the age-65 flag is not set and the answer can change NJ tax**: line 43 with the largest exclusion the missing facts allow is below line 43 as supplied; decides lines 28a and 28b; False refused against a set 65 flag | Not taken; `nj.nj_1040.line_28b.not_computed` reported |
| `NJ` | `eligible_spouse_income` | Married/Joint, 2024–2025 | **Required when exactly one spouse is 62 or older** and the cap can change NJ tax; that spouse's own line 27 income, which caps line 28b | Not taken |
| `PA` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' obligations, added to PA-40 line 2; at most `tax_exempt_interest` | Not taken |
| `PA` | `spouse_eligibility_income` | Married/Sep, 2024–2025 | **Required when the filer's own Schedule SP eligibility income is at most $15,250 plus $9,500 per dependent child** and `separated_from_spouse` is not True; the spouse's Column C eligibility income for Table 2 | Not taken |
| `PA` | `separated_from_spouse` | Married/Sep, 2024–2025 | Optional; True selects Schedule SP Table 1 with the filer's income only; absent, Table 2 (reported as `pa.schedule_sp.married_table`) | Not taken |
| `PA` | `state_wages` | All statuses, 2024–2025 | Optional; W-2 box 16, replacing `w2_income` on PA-40 line 1a (it includes elective deferrals and the option spread); absent with wages, reported as `pa.pa_40.line_1a.federal_wages` | Not taken |
| `PA` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the PA-taxable part, added to PA-40 line 8; at most a positive `schedule_1_income` | Not taken |
| `NY` | `spouse_claims_itemized_deductions` | Married/Sep, 2024–2025 | Optional; True if the spouse itemizes on the NY return, which makes this return itemize even below the standard deduction; False forces the standard deduction (IT-201 instructions, line 34); absent, the larger is taken and `ny.itemized_deductions.separate_spouse_consistent` is reported | Not taken |
| `NY` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' obligations, added on IT-201 line 20; 0 allowed; at most `tax_exempt_interest` | Not taken |
| `NY` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the New York-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest is subtracted on IT-201 line 31 | Not taken; `schedule_1_income` is taxed in full |
| `NY` | `public_employee_414h_contributions` | All statuses, 2024–2025 | Optional, nonnegative; W-2 414(h) contributions added on IT-201 line 21. Absent on a return with wages: 0, reported as `ny.it201.line_21.no_414h_contributions` | Not taken; line 21 is 0, reported the same way |
| `OR` | `spouse_claims_itemized_deductions` | Married/Sep, 2024–2025 | Optional; True if the spouse itemizes on the OR return, which makes this return itemize even below the standard deduction; False forces the standard deduction (OR-40 instructions, Table 5); absent, the larger is taken and `or.itemized_deductions.separate_spouse_consistent` is reported | Not taken |
| `VA` | `spouse_virginia_adjusted_gross_income` | Married/Joint, 2024–2025 | **Required**; signed whole dollars, 0 valid; the graph computes the Spouse Tax Adjustment | Not taken (OTS never computes line 17) |
| `VA` | `filer_born_on_or_before_january_1_1939`, `spouse_born_on_or_before_january_1_1939` | Filer: all statuses; spouse: Married/Joint and Married/Sep; 2024–2025 | Optional; absent means born later, reported where income reduced the age deduction | Not taken |
| `VA` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the Virginia-taxable part, 0 allowed, at most a positive `schedule_1_income`; the exempt rest is subtracted on Form 760 lines 5 and 6 | Not taken; `schedule_1_income` is taxed in full |
| `VA` | `taxable_social_security` | All statuses, 2024–2025 | Optional; the Social Security part of the exempt rest (line 5), which also lowers the age-deduction income test; absent, 0, reported where it matters | Not taken |
| `VA` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; the part from other states' obligations, Schedule ADJ line 1; 0 allowed; at most `tax_exempt_interest` | Not taken |
| `VA` | `itemized_deductions` | All statuses, 2024–2025 | Prepared Virginia Schedule A line 19; see below | Not taken |
| `NC` | `spouse_claims_itemized_deductions` | Married/Sep, 2024–2025 | **Required**; True if the spouse itemizes on the N.C. or the federal return, which makes the N.C. standard deduction 0 (D-401 p. 14); False is valid | Not taken; OTS always takes the standard deduction and reports `nc.d400.line_11.ots_separate_standard_deduction` |
| `OH` | `spouses_both_have_qualifying_income` | Married/Joint, 2024–2025 | **Required**; both boolean values compute; the spec applies the percentage, cap and 2025 MAGI limit | Not taken |
| `OH` | `other_business_income` | Every status, 2024–2025 | Business income other than Schedule C that is in federal AGI, signed; **required** (0 allowed) with nonzero `rental_income`, otherwise 0, reported when `schedule_1_income` is nonzero | Not taken |
| `OH` | `taxable_other_income` | All statuses, 2024–2025 | **Required when `schedule_1_income` is nonzero**; the part in Ohio AGI, 0 allowed, at most a positive `schedule_1_income`; the rest (state tax refunds, Social Security, railroad benefits) is deducted on IT 1040 line 2b | Not taken; `schedule_1_income` stays in Ohio AGI, reported as `oh.ots.schedule_1_income.not_deducted` |
| `OH` | `taxable_exempt_interest` | All statuses, 2024–2025 | **Required when `tax_exempt_interest` is nonzero**; interest on other states' obligations, Schedule of Adjustments line 1; 0 allowed; at most `tax_exempt_interest` | Not taken; reported as `state.tax_exempt_interest.not_added` |
| `OH` | `retirement_income` | All statuses, 2024–2025 | Optional; retirement income in Ohio AGI for the retirement income credit (Schedule of Credits line 2, up to $200); absent, 0, reported (at any age; the credit has no age test) on a return with at least $501 of `taxable_other_income` where the credit could lower the tax | Not taken |

`spouses_both_have_qualifying_income` is true when each spouse separately has
at least $500 of qualifying income. Qualifying income is income included in
Ohio adjusted gross income other than interest, dividends and distributions,
capital gains, and rents and royalties (R.C. 5747.05(E); IT 1040 Schedule of
Credits line 12). Wages count. Amounts deducted on the Ohio Schedule of
Adjustments, such as business income under the business income deduction or
Social Security, are not in Ohio AGI and do not count.

Ohio's results, facts, assumptions and known gaps are summarised in
[docs/states/OH.md](states/OH.md).

Mississippi's results, facts, assumptions and known gaps are summarised in
[docs/states/MS.md](states/MS.md).

For MS MFJ, supply **both actual Column A/B Mississippi AGIs, Form 80-105
line 13** (from their respective page-2 line-66 columns), before deductions
and exemptions:

```python
from tenforty.state_facts import MS

facts = MS(
    taxpayer_adjusted_gross_income=41_611,
    spouse_adjusted_gross_income=20_000,
)
```

Each is a finite signed whole-dollar amount. Explicit `0` is supplied;
`None` is missing and refuses graph/auto MFJ. Both columns are used exactly.
Neither is derived from a rounded household sum or an inferred ownership
split. The graph's household page-2 computation is only a consistency
reference for MFJ. A two-column rounded entry differs from its rounded
household entry by at most one dollar. The validity bound is the sum of
those per-entry bounds: six modeled natural income entries plus the claimed
half-SE-tax adjustment currently give seven dollars. `taxable_other_income`
is a whole-dollar sum of entries and adds nothing to the bound. Zero aggregate entries
remain in that budget because signed owner-specific amounts may offset.
A column sum outside the source-derived bound refuses the whole request.
This is not a tax tolerance: the actual supplied columns determine tax.
The bound neither proves ownership nor selects a value from an interval.
It covers only additive state-recognized totals within the supported income
model, including the actual claimed federal SE deduction. It does not cover
arbitrary MS adjustments, basis/exclusion differences or independently
recomputed per-spouse SE taxes; those require prepared state handling.

`MS(head_of_family_eligible=...)` applies to federal HoH and QSS. For
`Head_of_House`, it is optional: the documented no-special-circumstances
baseline is that the qualifying person lives in the home all year. A
qualifying parent living elsewhere is a known special circumstance supplied
as explicit False, selecting MS Single. The baseline is silent and produces
no assumption record. For federal QSS (`Widow(er)`), the fact is required;
the federal status alone does not establish the MS dependent condition.

True asserts all MS Head of Family conditions, including an actual qualifying
dependent residing in the maintained household for the required year; it
selects MS HoF and requires `num_dependents >= 1`. False explicitly selects
MS Single amounts; it does not certify that Single is a lawful MS status.
A still-married federal HoH filer can be considered unmarried federally after
six months apart, while MS married HoF requires living apart from the spouse
for the entire year (MS instructions p. 6). Such a filer may require an MS
married return, not Single: neither the HoH baseline nor False represents
that special circumstance. Use prepared state handling with the actual MS
status and spouse information. Other residence exceptions (part-year residence,
birth/death, temporary absence) also require checking actual MS qualification;
False is appropriate only when Single itself is lawful.
None refuses graph/auto QSS and uses the resident-dependent
baseline for HoH. True or baseline eligibility requires an actual dependent;
a zero count refuses rather than inventing one. For QSS neither the federal
label nor a positive dependent count implies eligibility. No dependent is synthesized.
Death-year federal MFJ remains MFJ and requires the two AGI facts.

The two MFJ AGI facts and QSS qualification have no default. The documented
HoH baseline produces no assumption record. Mississippi stays in auto scope.
The independent ambiguity and QSS witnesses are archived in
[the review derivation](validation/derivations/ms-pr447-review-independent.md).

The MS instructions (2024 and 2025 pp. 5/7) permit allocating deductions and
exemptions between spouses and direct choosing the least tax. The graph
computes that minimum exactly. For rounded column AGIs `a,b` and the total
deduction plus exemption `K`, the taxed balance is
`max(0, a+b-K-min(10000,max(0,a))-min(10000,max(0,b)))`. Allowances remove the
income above each available zero-rate band first; the source derivation
proves that bound is attainable, including the negative-column combination
rule. There is no numerical optimizer. A suboptimal taxpayer-chosen
allocation is not reproduced through the natural API; prepared-form callers
can use raw `UsePreparedAllocation`, `PreparedSpouseDeduction`, and
`PreparedSpouseExemption` controls instead. The source arithmetic and proof
are archived in
[the MS derivation](validation/derivations/ms-2024-2025-exemptions-rounding.md).


## Virginia Spouse Tax Adjustment and age deduction

The Virginia page, [docs/states/VA.md](states/VA.md), lists every Virginia
fact, assumption, refusal and decision.

`spouse_virginia_adjusted_gross_income` is the spouse's VAGI on a Virginia
joint return: the amount Form 760 asks for in the line 17 box, from the
separate-VAGI worksheet (line 19, spouse column). It includes the spouse's
share of income, additions and subtractions, among them the spouse's age
deduction. The filer's VAGI is line 9 less it. The graph runs the Spouse Tax
Adjustment Worksheet (2024 and 2025 instructions p. 12): each spouse's VAGI less
$930 and $800 per age box, the $259 shortcut, otherwise the rate-schedule tax of
the two parts in whole dollars, capped at $259. Explicit `0` is a one-earner
couple, which gets no adjustment. `None` refuses graph and auto joint returns:
`w2_income` is a household total and cannot show the split. Derivatives and
solves of a VA joint state or total tax refuse household income axes, since
the fixed spouse VAGI does not say whose hypothetical income it is.

The age deduction uses `filer_65_or_older` and `spouse_65_or_older`, which
match Virginia's birth-date test (born on or before January 1, 1960 for 2024,
1961 for 2025). It is income-based unless the person was born on or before
January 1, 1939, which the two optional `..._born_on_or_before_january_1_1939`
facts state; absent means born later, reported where income reduced the
deduction. AFAGI is federal AGI less `taxable_social_security`; conformity
adjustments are not carried. Married filing separately with an age box is
refused unless that person was born on or before January 1, 1939, because the
income test uses both spouses' AFAGI; the error says what to pass instead.

## Prepared state itemized deductions

Graph returns for 2024 and 2025 take one finite, nonnegative prepared amount
through `state_facts.AZ(itemized_deductions=...)`, `state_facts.CA(...)`, `state_facts.NC(...)`, `state_facts.MD(...)`,
`state_facts.ME(...)`, `state_facts.NY(...)`, or `state_facts.VA(...)`. A nonzero `itemized_deductions`, either amount in
`federal_itemized`, or `state_and_local_taxes` makes the state fact mandatory.
Explicit zero counts as supplied. With no expense signal, omission has a
zero baseline. `available()` reports the criterion under `required_when`.
A missing fact refuses the whole batch and identifies the expanded row.

| State | Prepared amount | Graph calculation |
| --- | --- | --- |
| AZ | Form 140 line 43 itemized amount | Compare with the Arizona standard deduction independently of the federal election. |
| CA | Schedule CA (540) Part II line 29: itemized deductions after the federal-AGI limitation, before the line 30 comparison with the standard deduction | Compare with the California standard deduction independently of the federal election. Married/RDP filing separately reports `ca.itemized_deductions.separate_spouse_consistent`: both spouses must make the same choice, and the return assumes they do. |
| NY | Form IT-196 line 49 | Compare with the New York standard deduction independently of the federal election. |
| NC | D-400 line 11, after Schedule A limits | Compare with the NC standard deduction independently of the federal election. |
| MD | Form 502 line 17a less 17b | Apply the 2025 federal-AGI reduction, then compare with Maryland standard if Form 1040 actually itemized. |
| ME | Schedule 2 line 7 after the state cap and exclusions | Compare with Maine standard if Form 1040 actually itemized, then apply the Maine AGI phaseout. |
| VA | Schedule A line 19 | Used exactly when Form 1040 actually itemized, even below the Virginia standard deduction (Form 760 instructions p. 11). |

New Jersey has no itemized deduction. Its own two deductions are separate
facts: `state_facts.NJ(property_tax_deduction=...)` is NJ-1040 line 41 (the
Worksheet H result, 0 when the $50 credit is taken) and
`medical_expense_deduction=...` is line 31 (Worksheet F, expenses over 2% of
NJ gross income). Both are required, explicit zero included, when any federal
itemized expense is present, under any federal election. Without that signal
they default to zero; the line 41 default is reported on every graph return as
`nj.nj_1040.line_41.property_tax_deduction_not_claimed`, since homeowners and
tenants who deduct and filers who take the credit are both common. The line
31 zero is silent, not reported as an assumption: a filer with medical
expenses over 2% of NJ gross income passes `medical_expense_deduction`. Line 41
above $15,000, the Worksheet H limit, is refused; the $7,500 limit for spouses
filing separately who share a main home is not checked.

For MD, ME and VA, forcing federal `"Standard"` waives the input requirement.
`"Auto"` still requires the prepared amount when expenses are present. CA, NC
and NY require it under either federal election. Prepared amounts are held fixed during derivatives and solves.

### Married filing separately: the spouse's deduction election

Six states tie a separate filer's deduction to the spouse's, through one fact
name, `spouse_claims_itemized_deductions` (Married/Sep only):

| State | Form rule | Fact | Absent |
|---|---|---|---|
| NC | Standard deduction 0 when the spouse itemizes on the N.C. or the federal return (D-401 p. 14; IRC 63(c)(6)(A)) | **Required**, no default (`tenforty-nbkr`); True means either return | Refused |
| CA, AZ, NY, OR, MS | Both spouses itemize or both take the standard deduction (CA booklet line 18; AZ 140 Box 6; NY IT-201 line 34; OR-40 Table 5; MS 80-100 Deductions) | Optional (`tenforty-s48h.131`); True means the spouse's state return | The larger is taken and `<st>.itemized_deductions.separate_spouse_consistent` is reported |

True makes the return itemize (the prepared amount, 0 when absent) even below
the standard deduction; in the five optional states False makes it take the
standard deduction even when itemizing is larger. NC's fact is required
because the N.C. chart turns on it directly and the difference is up to the
full $12,750 standard deduction; the five others keep the long-standing larger-of
default, now reported, so no separate return that computed before refuses.
The fact is the spouse's election, not the federal `standard_or_itemized`.
The browser cannot enter these facts and refuses requests that require one.
Raw graph runtimes accept prepared form-line inputs directly, with omission
defaulting to zero. NC's raw `nc_d400_QualifyingChildren` is a typed count.
Fractional and negative values fail at assignment. The expense-based checks are part of the public request
contract.


## California alternative minimum tax

California has its own alternative minimum tax (Schedule P (540)), which
tenforty does not compute yet (tenforty-s48h.86). Graph California returns
for 2024 and 2025 take Form 540 line 61, the Schedule P (540) line 26 amount,
as `state_facts.CA(alternative_minimum_tax=...)`: finite and nonnegative, with
an explicit zero counting as supplied. A nonzero `incentive_stock_option_gains`
makes it required. Itemizers with large property taxes or other Schedule P
adjustments can owe it without any, so supply it whenever Schedule P gives a
tax; absent, it is zero.
## New York household credit on a separate return

A New York married-filing-separately return claims the household credit (IT-201
line 40, Table 3) from both spouses' federal AGI and dependents, which the
inputs cannot show. Graph returns for 2024 and 2025 take them as
`state_facts.NY(spouse_federal_agi=..., spouse_dependents=...)`, on
Married/Sep only: the spouse's federal AGI is signed (IT-201-I note 2 allows
zero or a loss), and the two come together or not at all. Without them no
household credit is claimed, and the return reports
`ny.household_credit.separate_spouse_not_supplied`. The credit is allowed only
when the spouses' combined federal AGI is $32,000 or less.

## California income additions and subtractions

Graph California returns for 2024 and 2025 take the rest of the Schedule CA
(540) Part I line 27 totals as
`state_facts.CA(income_subtractions=..., income_additions=...)`: column B
(subtractions) and column C (additions), each zero when absent. They are the totals **less** what tenforty enters itself: leave out the other-state bond interest in `taxable_exempt_interest` (line 2, column C), the exempt part of `schedule_1_income` (`schedule_1_income` less `taxable_other_income`, column B), and the difference between `state_wages` and `w2_income` (line 1). An amount left in is counted twice; tenforty cannot detect that, because each fact is a single total. Either
total can be negative, and the form's transfer rule builds Form 540 lines 14 and
16: "If column B is a negative number, transfer the amount as a positive number
to Form 540, line 16"; "If column C is a negative number, transfer the amount as
a positive number to Form 540, line 14" (Schedule CA instructions, line 27, both
years). California AGI (line 17) can be negative. The exemption-credit phase-out
still keys on federal AGI (line 13).

## Mississippi income entries and limits

For non-joint returns, the MS graph rounds each supported page-2 entry
before adding income and subtracting adjustments. For MFJ these household
entries supply the consistency reference, while the actual columns are facts. Wages feed line 38; net business income line 39;
federal capped net capital gain/loss line 40; rental/Schedule E line 41;
taxable interest line 43; total ordinary dividends line 44. Qualified
dividends are included in that total once. Line 61 carries the claimed
federal half-SE-tax deduction, rounded to MS whole dollars. The current
natural API carries no other named above-AGI adjustment inputs. Prepared
raw MS adjustment lines 50-64 are rounded individually. Ordinary state-taxable
income is assumed; special MS/federal basis differences and excluded income
need prepared state data.

For MS, a nonzero `schedule_1_income`, `state_adjustment`,
`dependent_exemptions`, `itemized_deductions`, or `state_and_local_taxes`,
or a nonzero `federal_itemized` regular-tax amount (which lowers through the
same itemized aggregate), raises `UnsupportedInputError`. Those aggregates cannot identify a clean MS
amount/category: the generic federal other-income bucket may include MS-exempt
income, and the itemized/tax aggregates cannot reconstruct MS Schedule A.
Prepared raw MS form inputs can represent those categories. Other states'
contracts are unchanged. Federal-only QBI, AMT and below-AGI Schedule 1-A
inputs retain their federal effects and are not MS AGI deductions.

Raw prepared-AGI callers can supply `UsePreparedAGI` and
`PreparedHouseholdAGI` with `SpouseAGI` for direct form-entry rounding checks.
Those graph controls do not replace or default a missing natural MS fact.

The raw runtime enforces `Required` when an expression reads the fact. Its
prepared Mississippi path can bypass the actual AGI columns, so the manifest
marks joint raw outputs as limited by both AGI facts. The public Python surface
requires both columns before evaluation. Use that surface for the validated
joint-return contract.

## Rules

- **Models.** Models are frozen and strict. Booleans are not coerced from `1`
  or `"true"`, and unknown fields raise. `None` means "not supplied". An
  explicit `False` is supplied.
- **One model per state.** Pass one model, or a tuple of models for distinct
  states. In `evaluate_returns` the tuple selects facts by each row's state.
  It is never crossed or zipped like a list input, so a fact cannot vary among
  rows of the same state in one call. To compare `True` with `False`, make two
  calls.
- **Where a supplied field applies.** A field applies to the rows of its state
  whose filing status it declares, in cross and zip mode alike. Rows of that
  state with another status ignore it. The call raises
  `UnsupportedInputError` if:
  - a model matches no requested state;
  - a supplied field applies to no row;
  - any row of the model's state is in a year the field does not exist in.

  The last two carry code `unsupported_input` and `identifier` the field's
  `state_facts` path, such as
  `state_facts.OH.spouses_both_have_qualifying_income`.
- **Facts never change which backend computes a return.** A supplied fact
  that the selected backend does not honour raises. There is no fallback to
  another backend.
- **Required facts.** Some facts have no default (see below). Every row whose
  backend, state, year and status needs one must have it. Otherwise the call
  raises `UnsupportedInputError`, and the message names the fact and shows how
  to pass it. Ohio is in graph scope, so the default, `backend="auto"`, meets
  its requirements; `backend="ots"` does not.
- **Checked before anything runs.** Every check runs before any return is
  computed, under every `on_error` policy. A batch is refused whole; it never
  yields partial results or NaN rows for these errors.
- **Derivatives and the solver.** `marginal_rate(s)` and `solve_for_income`
  take the same facts. A fact is held fixed and is never a derivative axis.
  MS MFJ state/total-tax household-income derivatives and solves raise
  `UnsupportedInputError`: the two fixed AGIs do not identify which spouse
  owns a hypothetical change. Explicit federal-only outputs remain supported.
  A federal-only solve does not supply updated MS facts for its prospective
  income; those must be provided before computing the resulting MS return.

## Blindness

`filer_blind` and `spouse_blind` give the federal additional standard
deduction. Maine's 2024 and 2025 returns also count them as the blind boxes of
the Form 1040ME line 17 standard deduction (lines 12b and 12d), so Maine
records no blindness assumption; a Maine married-filing-separately return with
a spouse box can record `me.form_1040me.line_13.spouse_exemption_not_included`
instead. No other state return applies its own blindness exemption, deduction
or credit. A blind flag on a state return records one assumption per provision
the state has and tenforty does not apply (see the table under
[Reported assumptions](#reported-assumptions)).

A state return that reads a federal figure carrying the federal amount takes
it with that figure and needs no record:

- Colorado and South Carolina start from federal taxable income (Colorado
  still records its uncomputed line 4 addback above $300,000 of income).
- Montana: Form 2 line 2 is the federal standard deduction; tenforty starts
  from federal taxable income, which carries the same amount.
- Utah: the taxpayer tax credit starts at 6% of the Utah exemptions plus the
  federal standard or itemized deduction (TC-40 lines 12-16), so when the
  standard deduction is taken a blind box raises the initial credit by 6% of
  the federal per-box amount; an itemizing return's base does not change.
  Utah has no provision of its own, and the
  line 21 qualified-exempt test, which leaves the blind amount out, is not
  computed. tenforty does not phase the credit out (TC-40 lines 17-19) for
  any return, so above the phase-out base the credit, the blind part
  included, is too large.
- Iowa (IA 1040 line 2, federal taxable income) and New Mexico (PIT-1 line
  12, the federal standard deduction) take the federal amount too, but each
  also has a provision of its own that is recorded as not applied: Iowa's $20
  exemption credit and New Mexico's PIT-ADJ line 13 exemption.

North Dakota also starts from federal taxable income (ND-1 line 1b), but
tenforty's ND-1 subtracts a standard deduction by filing status from federal
AGI, so the federal blind amount is lost and the return records
`nd.nd_1.line_1b.federal_blind_deduction_not_applied`.

These state-years have no blindness provision and record nothing:
Alabama, Connecticut, Georgia, North Carolina, New York, Ohio, Pennsylvania,
Rhode Island and West Virginia for 2024-2025; North Carolina, Ohio and
Pennsylvania for 2023 and New York for 2018-2023 (OTS years); Louisiana for
2025, which repealed its exemption (Act 11 of the 2024 Third Extraordinary
Session); and New Hampshire for 2025, which no longer taxes interest and
dividends. States without an income tax have nothing to apply. Idaho also
waives its $10 Permanent Building Fund tax for a blind filer or spouse;
tenforty computes that tax for no return, so there is nothing to waive.

For Louisiana 2024 the record names the provision without an amount. The
2024 instructions fold the exemption into the tax table columns; the 2024
tax table (IT-540 (2024) D13 TT, p. 1 for Single and Married/Sep, p. 3 for
joint) states $4,500 or $9,000 plus $1,000 per exemption beyond the first
one or two, so a blind filer or spouse adds $1,000. That table reading is the
PR #651 reviewer's, from the same table the LA 2024 spec cites; the 2025
instructions' repeal note gives the same $1,000. To apply it, pass
`dependent_exemptions` as the full exemption dollar total with the status
base included, never a line 6F count or the $1,000 alone.

For Hawaii, pass `dependent_exemptions` as the final Form N-11 line 25 total.
A blind filer or spouse who claims the $7,000 disability exemption takes it in
place of that person's personal exemption; dependents' exemptions and the
disabled person's age exemption are then not added, while a non-disabled
spouse's personal and age exemptions still count (N-11 instructions p. 20: at
most $7,000 for one person, $8,144 with a non-disabled spouse under 65, $9,288
with one 65 or older, $14,000 if both are disabled).

On a married-filing-separately return where only `spouse_blind` is set, a
state record adds that the amount is missing only if the state's rules allow
it for that spouse on a separate return. The federal spouse box does not
establish that: AR, DE, HI, LA 2024, NM and the other states each condition
it on their own rules, and some (NM) describe the amount only for joint
returns. Do not add a spouse's amount to `dependent_exemptions` on a
separate return from the federal box alone. Colorado's addback and North
Dakota's record concern the federal deduction itself and carry no such
caveat.

New Hampshire 2024 allows a $1,200 exemption for each blind filer or spouse,
at any age (Form DP-10 line 8). It is not applied, and New Hampshire refuses
a nonzero `dependent_exemptions`, so the return records
`nh.dp10.line_8.blind_exemption_not_applied`. The source is the PR #651
reviewer's reading of the DRA interest and dividends FAQ and the DP-10 form
text; the first review could not download it.

A state whose provisions were not researched would record
`state.blindness.provision_not_researched`: a research gap, not a known
omission. No served state-year carries it now. In HI, IN, MD, NJ and, for
2024, LA a `dependent_exemptions` total that includes the blind exemption
applies it.

## Retirement income

Enter Social Security once as `social_security_benefits`. The graph calculates
the taxable part on federal line 6b. The states below that subtract it still
use federal AGI for tests that call for the federal amount. For pension,
IRA and unemployment amounts, check `state.retirement_income.not_applied`
for provisions outside the calculation.

California's `income_subtractions` excludes taxable benefits. With positive
benefits, confirm this by setting `income_subtractions_exclude_social_security=True`
when supplying the total. For rate and solve calls with benefits, vary
`social_security_benefits`. The raw benefit lines in Arizona, Illinois,
Maine, Oregon and Virginia overlap that input and are refused. The raw
North Carolina and Ohio deduction totals must exclude these benefits,
as must Indiana's other deductions. The graph already subtracts line 6b.

| Class | States | What happens |
|---|---|---|
| Subtracts federal line 6b | AZ, CA, IL, IN, ME, NC, NY, OH, OR, VA | No omission notice for Social Security. Other retirement income may still trigger one. |
| Massachusetts | MA | Form 1 has no Social Security line. Retirement distributions have separate rules. |
| Starts from federal AGI or taxable income | AL, AR, CO, CT, DC, DE, GA, HI, IA, ID, KS, KY, LA, MD, MI, MN, MO, MT, ND, NE, NM, OK, RI, SC, UT, VT, WI, WV | Check the notice for unmodeled exclusions. The 2025 Georgia and Iowa opt-in graphs have separate rules. |
| Builds its own income | MS (no Social Security line; taxable IRA and pension amounts are left out as qualified retirement income, recorded because an early distribution is taxable; unemployment is refused); NJ (no Social Security line; taxable IRA and pension amounts are refused); PA (none of the four reaches the return) | Left-out income is refused where the state taxes it, recorded otherwise (value `not_included`) |
| No individual income tax | AK, FL, NV, SD, TN, TX, WA, WY; NH (interest and dividends only) | Nothing to apply |

Conflicting amounts are refused: a Virginia return that gives
`social_security_benefits` and also `state_facts.VA(taxable_social_security=...)`
(the Social Security part of `schedule_1_income`) carries the benefits twice.
Pass benefits on `social_security_benefits` only, and keep them out of
`schedule_1_income` and its state `taxable_other_income` facts.

## Dependent filers

`filer_claimable_as_dependent` (and, on a joint return,
`spouse_claimable_as_dependent`) applies the federal Standard Deduction
Worksheet for Dependents. No state rule for a filer who can be claimed as a
dependent was researched, and no state return applies one. Every taxing
state return with a flag that counts records one assumption:

- `state.claimable_dependent.follows_federal_figure` where the 2024-2025
  graph reads a federal figure that carries the limit: federal taxable income
  (CO, IA, MT, SC) or the federal deduction (NM, UT). These returns change
  with the flag.
- `state.claimable_dependent.provision_not_researched` on every other taxing
  state and on every OTS year. On the graph, MO and OR read the federal income
  tax and MA, MD, ME and VA read whether the federal return itemizes, so those
  returns can change through the federal figure; the record says which.

States without an income tax record nothing.

## Which defaults are acceptable

- **Acceptable:** a documented default that describes the *no special
  circumstances* case, which a caller can tell doesn't fit them. Examples:
  under 65, not blind, a full-year resident, not claimable as someone else's
  dependent. These stay silent.
- **Not acceptable:** a default that picks between two common situations with
  a material dollar effect, where neither is the obvious baseline. Such a case
  requires a fact. Until an input for it exists, it is reported as an
  assumption on every return it touches, and is never silent.

`tenforty.state_facts.DEFAULT_INVENTORY` records the category of each default
as an explicit decision: `baseline`, `required` or `transition`.

## Reported assumptions

`InterpretedTaxReturn.assumptions` lists the recorded conventions that entered
the selected backend's computation because no input supplied them:

| Result | `assumptions` (scalar) | `assumptions` column (batch) |
|---|---|---|
| Success, nothing recorded | `()` | `[]` |
| Success, conventions recorded | `Assumption` records | each record's canonical JSON |
| Failed return | `None` | null |

An `Assumption` has five fields:

- `id`: stable;
- `state`;
- `input_path`: the input that would replace it, or `None` if none exists yet;
- `value`: a JSON scalar;
- `text`: an explanation, which may be reworded.

Records are ordered by `id`. `Assumption.from_json` decodes a batch element.
Coverage is deliberately narrow: `()` means no *recorded state convention*. It
does not mean the return makes no assumptions.

| Convention | Where | Backends | Replaced by |
|---|---|---|---|
| `ma.form_1.line_11.one_earner` | MA Married/Joint, every year, without `filer_self_employment_income` and `spouse_self_employment_income`: line 11 is one line from `w2_income` (box 1) and the household's self-employment tax, capped at $2,000; the deduction can be understated where both spouses paid. Not recorded on a split return (graph, 2024-2025), where each spouse's line comes from their own covered wages and self-employment tax | OTS and graph | per-spouse wages without self-employment income, tenforty-r6ap (not yet an input) |
| `ar.ar1000f.line_7a.blind_personal_credit_not_applied` | AR, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $29 personal tax credit per blind filer or spouse (AR1000F line 7A) is not applied; Arkansas tax can be overstated | graph (`not_applied`) | not yet an input |
| `az.form_140.line_39.blind_exemption_not_applied` | AZ, 2024-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint or Married/Sep return: the $1,500 blind exemption (box 9, line 39) is not applied; Arizona tax can be overstated | OTS and graph (`not_applied`) | not yet an input |
| `ca.form_540.line_8.blind_exemption_credit_not_applied` | CA, 2018-2025, with `filer_blind`, or `spouse_blind` on a married return: the blind exemption credit (line 8; $149 for 2024, $153 for 2025; amounts for 2018-2023 not checked) is not applied; California tax can be overstated | OTS and graph (`not_applied`) | not yet an input |
| `co.dr_0104.line_4.deduction_addback_not_computed` | CO, 2024-2025, with a blind flag counted on the return and positive income inputs (the `federal.form_8960` upper bound on AGI) over $300,000: the federal additional standard deduction for blindness reaches Colorado through federal taxable income, but the line 4 addback of a federal deduction over $12,000 ($16,000 joint) above $300,000 of federal AGI is not computed; Colorado tax can be understated | graph (`not_computed`) | not yet an input |
| `dc.d40.line_18.blind_standard_deduction_not_applied` | DC, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the additional standard deduction for blindness (Schedule S Calculation G-1, D-40 line 18; $1,950 single and head of household or $1,550 otherwise for 2024, $2,000 or $1,600 for 2025) is not applied; DC tax can be overstated | graph (`not_applied`) | not yet an input |
| `de.pit_res.line_21.blind_standard_deduction_not_applied` | DE, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $2,500 additional standard deduction per blind box (PIT-RES line 21, standard deduction only) is not applied; Delaware tax can be overstated | graph (`not_applied`) | not yet an input |
| `hi.n11.line_25.disability_exemption_not_applied` | HI, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $7,000 disability exemption for a blind person, in place of that person's $1,144 personal exemption (N-11 line 25, Form N-172 certification), is not applied unless `dependent_exemptions` gives the final line 25 total that includes it (no dependents' or own age exemption beside it; a non-disabled spouse's amounts still count); Hawaii tax can be overstated | graph (`not_applied`) | `dependent_exemptions` (final line 25 total) |
| `ia.ia_1040.line_8.blind_exemption_credit_not_applied` | IA, 2024-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the federal additional standard deduction reaches Iowa through federal taxable income (line 2), but the $20 exemption credit per blind filer or spouse (Step 3 line b, line 8) is not applied; Iowa tax can be overstated | graph (`not_applied`) | not yet an input |
| `id.form_40.line_16.blind_standard_deduction_not_applied` | ID, 2024-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the additional standard deduction for blindness (line 12b, Standard Deduction Worksheet line 5, line 16; $1,950 or $1,550 per box for 2024, $2,000 or $1,600 for 2025) is not applied; Idaho tax can be overstated | graph (`not_applied`) | not yet an input |
| `il.il_1040.line_10c.blind_exemption_not_applied` | IL, 2024-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the $1,000 blind exemption (line 10c) is not applied; Illinois tax can be overstated | graph (`not_applied`) | not yet an input |
| `in.it40.schedule_3_line_4.blind_exemption_not_applied` | IN, 2024-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the $1,000 blind exemption (Schedule 3 line 4) is not applied unless `dependent_exemptions` gives a Schedule 3 total that includes it; Indiana tax can be overstated | graph (`not_applied`) | `dependent_exemptions` (Schedule 3 total) |
| `ks.k40.line_4.blind_standard_deduction_not_applied` | KS, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the blind boxes of the K-40 line 4 standard deduction ($850 per box single and head of household, $700 married) are not applied; Kansas tax can be overstated | graph (`not_applied`) | not yet an input |
| `ky.form_740.blind_personal_tax_credit_not_applied` | KY, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $40 personal tax credit per legally blind filer or spouse (Schedule ITC Section B, Form 740 line 17) is not applied; Kentucky tax can be overstated | graph (`not_applied`) | not yet an input |
| `la.it540.line_6.blind_exemption_not_applied` | LA, 2024, with `filer_blind`, or `spouse_blind` on a married return: the $1,000 additional exemption for a blind filer or spouse (IT-540 lines 6A and 6B, which set the tax table column; 2024 tax table pp. 1 and 3) is not applied unless `dependent_exemptions` gives the full exemption dollar total, the $4,500 or $9,000 base included, that includes it; Louisiana tax can be overstated. Repealed for 2025 | graph (`not_applied`) | `dependent_exemptions` (full exemption total) |
| `ma.form_1.line_2d.blindness_exemption_not_applied` | MA, 2018-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the blindness exemption ($2,200 for 2024-2025, line 2d; amounts for 2018-2023 not checked) is not applied; Massachusetts tax can be overstated | OTS and graph (`not_applied`) | not yet an input |
| `ma.schedule_b.line_11.collectibles_not_separated` | MA graph returns, 2024-2025, with a positive `collectibles_gain`: the Form 1 instructions put long-term collectibles gain on Schedule B line 11, with its own deduction (line 27) and rate; here it stays in the Schedule D long-term gain at 5%, so the Schedule B treatment is not computed and Massachusetts tax can differ. Not reported for `unrecaptured_section_1250_gain` alone | graph (`collectibles_gain`); OTS refuses the input | a Massachusetts collectibles input (not yet an input) |
| `md.form_502.line_19.blind_exemption_not_applied` | MD, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $1,000 blind exemption (line 19) is not applied unless `dependent_exemptions` gives a line 19 total that includes it; Maryland tax can be overstated | graph (`not_applied`) | `dependent_exemptions` (line 19 total) |
| `me.form_1040me.line_13.spouse_exemption_not_included` | ME, 2024-2025, Married/Sep with `spouse_65_or_older` or `spouse_blind` and `dependent_exemptions`, rounded to whole dollars as line 18 rounds it, below $10,000 (2024) or $10,300 (2025): the spouse's box enters the line 17 standard deduction calculation, which requires that you can claim an exemption for your spouse, but line 13 counts one exemption by default, or a supplied total between one and two exemptions is used as given; Maine taxable income can be too high by up to $5,000 or $5,150 | graph (`one_exemption` by default, `below_two_exemptions` for an incomplete supplied total) | `dependent_exemptions` (line 18 total for two exemptions) |
| `mi.mi_1040.line_9b.special_exemption_not_applied` | MI, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the special exemption for a blind person ($3,300 for 2024, $3,400 for 2025, line 9b) is not applied; Michigan tax can be overstated | OTS and graph (`not_applied`) | not yet an input |
| `mn.form_m1.line_4.blind_standard_deduction_not_applied` | MN, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the blind boxes of the Form M1 line 4 standard deduction table are not applied; Minnesota tax can be overstated | graph (`not_applied`) | not yet an input |
| `mo.mo_1040.line_14.blind_standard_deduction_not_applied` | MO, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the additional standard deduction for blindness (line 14) is not applied; Missouri tax can be overstated | graph (`not_applied`) | not yet an input |
| `ms.form_80_105.line_8.blind_exemption_not_applied` | MS, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $1,500 additional exemption per blind box (lines 8-10) is not applied; Mississippi tax can be overstated | graph (`not_applied`) | not yet an input |
| `mt.form_2.line_2.net_long_term_gain_not_entered` | MT graph returns (outside auto scope), 2024-2025, with a positive `collectibles_gain` or `unrecaptured_section_1250_gain`: Form 2 line 2 (net long-term capital gain, generally the lesser of federal Schedule D lines 15 and 16) has no input, so it stays zero and all long-term gain is taxed at Montana's ordinary rates; Montana tax can be too high. The same holds for any long-term gain (tracked separately) | graph | binding Form 2 line 2 to the federal Schedule D lines |
| `nd.nd_1.line_1b.federal_blind_deduction_not_applied` | ND, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: North Dakota starts from federal taxable income (ND-1 line 1b), which carries the federal additional standard deduction for blindness, but tenforty's ND-1 subtracts a standard deduction by filing status from federal AGI, so the federal blind amount is not applied; North Dakota tax can be overstated | graph (`not_applied`) | ND-1 from federal taxable income (not yet computed) |
| `ne.form_1040n.line_6.blind_standard_deduction_not_applied` | NE, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the blind boxes of the Nebraska standard deduction chart (line 2a, line 6; $1,950 or $1,600 per box for 2024, $2,000 or $1,650 for 2025) are not applied; Nebraska tax can be overstated | graph (`not_applied`) | not yet an input |
| `nh.dp10.line_8.blind_exemption_not_applied` | NH, 2024, with `filer_blind`, or `spouse_blind` on a married return: the $1,200 exemption for each blind filer or spouse, at any age (DP-10 line 8), is not applied, and `dependent_exemptions` is refused for NH; the interest and dividends tax can be overstated. No tax from 2025 | graph (`not_applied`) | not yet an input |
| `nj.nj_1040.line_8.blind_exemption_not_applied` | NJ, 2023-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the $1,000 blind or disabled exemption (line 8; 2023 amount not checked) is not applied unless `dependent_exemptions` gives a line 13 total that includes it; New Jersey tax can be overstated | OTS and graph (`not_applied`) | `dependent_exemptions` (line 13 total) |
| `nm.pit_adj.line_13.blind_exemption_not_applied` | NM, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the federal standard deduction, blind amount included, reaches PIT-1 line 12, but the PIT-ADJ line 13 exemption for a person 65 or older or blind (up to $8,000 per person, phased out by federal AGI) is not applied; New Mexico tax can be overstated | graph (`not_applied`) | not yet an input |
| `ok.form_511.line_11.blind_exemption_not_applied` | OK, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the $1,000 additional exemption per legally blind filer or spouse (Form 511 line 11) is not applied; Oklahoma tax can be overstated | graph (`not_applied`) | not yet an input |
| `or.or_40.line_17c.spouse_eligibility` | OR, 2024–2025, separate return using the spouse’s age increase. The spouse is assumed to have no gross income and not to be another taxpayer’s dependent. | graph and OTS (`estimate`) | none |
| `or.or_40.line_17.blind_standard_deduction_not_applied` | OR, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the blind boxes (lines 17b and 17d, $1,200 or $1,000 each) are not applied; Oregon tax can be overstated | OTS and graph (`not_applied`) | not yet an input |
| `or.or_40.line_6.severe_disability_exemption_not_applied` | OR, 2024-2025, on the same returns: the severe disability exemption credit for a permanently blind filer or spouse ($249 for 2024, $256 for 2025, lines 6a-6b, none above $100,000 of federal AGI) is not applied; Oregon tax can be overstated if the blindness is permanent | OTS and graph (`not_applied`) | not yet an input |
| `va.form_760.line_12.blind_exemption_not_applied` | VA, 2023-2025, with `filer_blind`, or `spouse_blind` on a married return: the $800 blind exemption (Section B, line 12; 2023 amount not checked) is not applied; Virginia tax can be overstated | OTS and graph (`not_applied`) | not yet an input |
| `vt.in111.line_4.blind_standard_deduction_not_applied` | VT, 2024-2025, with `filer_blind`, or `spouse_blind` on a married return: the blind boxes of the Vermont standard deduction ($1,200 per federal box for 2024, $1,250 for 2025, IN-111 line 4) are not applied; Vermont tax can be overstated | graph (`not_applied`) | not yet an input |
| `wi.form_1.line_15.blind_worker_transportation_credit_not_computed` | WI, 2024-2025, with `filer_blind`, or `spouse_blind` on a Married/Joint return: the blind worker transportation services credit (line 15) depends on transportation expenses tenforty has no input for, so it is not computed | graph (`not_computed`) | not yet an input |
| `state.blindness.provision_not_researched` | A state return with a blind flag set where the state's blindness provisions were not researched. No served state-year carries it now; it remains for a state-year added without research. tenforty applies none of the state's own; the federal additional standard deduction reaches the state only through federal figures the state return reads | graph (`not_researched`) | not yet an input |
| `state.retirement_income.not_applied` | A 2024-2025 return for a state with an income tax where `social_security_benefits`, `taxable_ira_distributions`, `taxable_pensions` or `unemployment_compensation` is positive and the state return does not apply its own rule from a federal line, or where `ira_distributions` or `pensions` exceeds its taxable amount (the untaxed part does not reach the state, which may tax some of it); the text names the inputs and says state tax may be overstated or understated. Not recorded for Social Security in AZ, CA, IL, IN, ME, NC, NY, OH, OR and VA (the state graphs subtract federal line 6b), MA (Form 1 has no Social Security line) or NJ and MS (their returns build income without it). State figures with this record are provisional | OTS and graph (`federal_treatment`; `not_included` on graph MS, NJ and PA, which build their own income) | not yet an input |
| `federal.retirement_distributions.no_additional_tax` | A 2024-2025 return with a positive `taxable_ira_distributions` or `taxable_pensions`: no 10% additional tax on early distributions (Form 5329) and no excise tax on a missed required minimum distribution is added | OTS and graph (`qualified`) | not yet an input |
| `state.claimable_dependent.follows_federal_figure` | CO, IA, MT and SC (federal taxable income) and NM and UT (federal deduction), 2024-2025 graph, with `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a Married/Joint return: the state return takes the federal Standard Deduction Worksheet for Dependents through that figure; the state's own rule for a dependent filer was not researched and is not applied | graph (`follows_federal`) | not yet an input |
| `state.claimable_dependent.provision_not_researched` | Every other taxing state return with a flag that counts, graph and OTS: whether the state has its own rule for a dependent filer (a reduced deduction, exemption or credit) was not researched, and none is applied. On the graph the text adds the federal figure that reaches MO and OR (federal income tax) or MA, MD, ME and VA (the federal itemize election) | OTS and graph (`not_researched`) | not yet an input |
| `pa.pa_40.joint_class_household_totals` | PA Married/Joint, 2023-2025, with a nonzero `self_employment_income`, `short_term_capital_gains`, `long_term_capital_gains` or `rental_income`: PA-40 lines 4, 5 and 6 take household totals, so one spouse's class loss is netted against the other's income, which PA does not allow. With `filer_self_employment_income` and `spouse_self_employment_income` (graph, 2024-2025) line 4 adds each spouse's positive business result, so only a nonzero gain or rental amount brings the record, and its text names lines 5 and 6 only | OTS and graph (`household_totals`) | line 4: the per-spouse self-employment pair (graph, 2024-2025); lines 5 and 6: per-spouse PA class inputs, tenforty-s48h.75 (not yet an input) |
| `pa.pa_40.line_1a.federal_wages` | PA, 2023-2025, with nonzero `w2_income` (on graph, while `state_facts.PA.state_wages` is absent): line 1a is federal W-2 box 1, so elective deferrals PA taxes are missing | OTS and graph (`w2_box_1`) | `state_facts.PA.state_wages` (graph) |
| `pa.pa_40.line_5.federal_gains` | PA, 2023-2025, with a nonzero `short_term_capital_gains` or `long_term_capital_gains`: line 5 is the federal figure as given; a federal loss carryover, capital gain distributions (PA dividends) and PA basis differences are not adjusted | OTS and graph (`federal_figures`) | PA Schedule D inputs (not yet an input) |
| `pa.schedule_sp.married_table` | PA Married/Sep, 2024-2025, graph, with `spouse_eligibility_income` supplied and `separated_from_spouse` absent: Schedule SP uses the married Table 2 | graph (`false`) | `state_facts.PA.separated_from_spouse` |
| `federal.qbi.rental_not_qualified_ots_pre_2024` | Any return on OTS (`backend='ots'` or `'auto'`) for 2018-2023 with a nonzero `rental_income` (`state` is null): OTS computes no QBI deduction before 2024 (tenforty-nt4h), so the computation excludes rental income from QBI and a rental that qualifies under section 199A may change the deduction and the tax (2018 Form 1040 instructions QBI worksheet, p. 38). 2024-2025 do not include rental income in QBI either; tenforty-iprv | OTS (`not_qualified`); graph covers 2024-2025 only | Form 8995 orchestration for OTS before 2024, tenforty-nt4h |
| `federal.schedule_8812.credits_not_applied_ots_pre_2023` | Any return on OTS for 2018-2022 with `num_dependents > 0` (`state` is null): OTS takes the dependent credits as a supplied line tenforty does not fill, so neither the child tax credit nor the credit for other dependents is applied and `federal_child_tax_credit` is 0; `federal_total_tax` can be overstated by up to $2,000 per qualifying child and $500 per other dependent. The 2021 text says instead that only the $500 credit for other dependents is missing from `federal_total_tax` for a filer with a U.S. main home for more than half the year, since the 2021 child tax credit is refundable (Schedule 8812 lines 14h and 14i), and that advance payments are not reconciled | OTS (`not_applied`); graph covers 2024-2025 only | none |
| `federal.schedule_a.line_18.election_not_applied_ots_pre_2020` | Any return on OTS for 2018-2019 with `standard_or_itemized="Itemized"` where the program does not report taking Schedule A (`state` is null): OTS has no Schedule A line 18 election and takes the larger deduction. A return that itemized anyway carries no record | OTS (`larger_deduction`); graph covers 2024-2025 only | none |
| `federal.form_8960.niit_not_computed_ots_pre_2024` | Any return on OTS for 2018-2023 where at least one of `taxable_interest`, dividends (the larger of `ordinary_dividends` and `qualified_dividends`, counted once), `short_term_capital_gains`, `long_term_capital_gains`, `rental_income` and `schedule_1_income` is positive, and the positive parts of those amounts plus `w2_income` and `self_employment_income` add up to more than $200,000 (Single, Head_of_House), $250,000 (Married/Joint, Widow(er)) or $125,000 (Married/Sep) (`state` is null). That sum is an upper bound on modified AGI, so the record can appear on a return whose net investment income tax is zero | OTS (`not_computed`); graph covers 2024-2025 only | none |
| `federal.form_8959.additional_medicare_not_computed_ots_pre_2024` | Any return on OTS for 2018-2023 with `w2_income` over $200,000 (Single, Head_of_House, Widow(er)), $250,000 (Married/Joint) or $125,000 (Married/Sep) (`state` is null). The tax is figured on W-2 box 5 Medicare wages, which can exceed box 1, so it can also apply to a return without the record | OTS (`not_computed`); graph covers 2024-2025 only | none |
| `federal.schedule_se.joint_one_schedule_se` | Married/Joint, 2024-2025, when net earnings from self-employment (Schedule SE line 4a, 92.35% of a positive `self_employment_income`) are at least $400 (line 4c) (`state` is null): one Schedule SE is figured for the household, with all self-employment income one spouse's and all `w2_income` the other spouse's, so line 8a is 0. From $400 a different split can change the tax (a positive share under $400 owes none; one spouse's loss does not reduce the other's earnings), so the record appears on every such return. Below $400, including a zero or negative total, no record appears even where one spouse's loss hides the other's taxable profit. Amounts are compared as the decimals written; the wage-base sentences need net earnings, or `w2_income` plus net earnings, strictly above the base in exact cents. The text adds that `federal_total_tax` can be understated if both spouses were self-employed only when net earnings exceed one line 7 wage base ($168,600 for 2024, $176,100 for 2025), and overstated if the self-employed spouse earned wages only when `w2_income` plus net earnings exceed it. Form 8959 Part II adds no case of its own: its threshold and wages (line 10) are the household's, and line 8 combines both spouses' Schedule SE line 6, so it changes only where a line 6 does | OTS and graph (`one_spouse`); OTS refuses self-employment income before 2024 | `filer_self_employment_income` and `spouse_self_employment_income`, with `filer_social_security_wages` and `spouse_social_security_wages` (graph, 2024-2025): a Schedule SE for each spouse, and the record does not appear |
| `federal.form_1040.line_12e.spouse_eligibility` | Married/Sep, 2024-2025, when the standard deduction counts the spouse's age or blindness. The spouse is assumed to have no gross income, file no return and be ineligible to be claimed as a dependent. | graph and OTS (`estimate`) | none |
| `federal.form_8995.qbi_loss_carryforward_not_tracked` | Any filing status, 2024-2025, with a qualified business net loss. For two businesses the calculation includes both spouses' deductible halves of self-employment tax. Omitting the loss carryforward can overstate a later year's deduction. | graph and OTS (`not_tracked`) | none |
| `federal.schedule_d.lines_18_19.final_amounts_as_supplied` | Any graph return, 2024-2025, with a positive `collectibles_gain` or `unrecaptured_section_1250_gain` (`state` is null): the amounts are used as the final Schedule D lines 18 and 19; the 28% Rate Gain Worksheet and the Unrecaptured Section 1250 Gain Worksheet are not worked, so no loss or carryover is allocated to these gains and no separately treated source (such as the section 1202 exclusion) is adjusted. A negative `short_term_capital_gains` is still refused beside either amount. The record is generic: it does not mean any particular source or loss was found. Declared in the manifest | graph (`as_supplied`); OTS refuses the inputs | the worksheet inputs (not yet inputs) |
| `federal.form_8615.not_applied` | Any return with `filer_claimable_as_dependent`, not Married/Joint, without `filer_65_or_older=True`, whose unearned-income inputs are over the year's Form 8615 threshold ($2,100 for 2018; $2,200 for 2019-2021; $2,300 for 2022; $2,500 for 2023; $2,600 for 2024; $2,700 for 2025) (`state` is null). The screen sums, exactly as the decimals were written, positive `taxable_interest`, the larger of `ordinary_dividends` and `qualified_dividends`, positive `rental_income` and `schedule_1_income`, and the positive net of the two capital gain inputs; it is not Form 8615 line 1, since an offsetting loss or the kind of other income can change that. Form 8615 is not computed: from 2020 it taxes part of the income at the parent's rate and can limit the child's AMT exemption; for 2018 and 2019 the text names the rates for estates and trusts, or the parent's rate by election, and no AMT limit. The age (under 65), support and parent conditions have no input; federal tax can be understated. The return is computed, not refused | OTS and graph (`not_applied`) | age, support and parent inputs (not yet inputs) |
| `federal.dependent_filer.joint_return_with_tax` | Married/Joint with `filer_claimable_as_dependent` or `spouse_claimable_as_dependent` and `federal_total_tax` above 0 (`state` is null): a married person who files jointly can be claimed as a dependent only on a joint return filed only to claim a refund of withheld or estimated tax, which a return with tax is not. The return is computed as the flags say | OTS and graph (`computed_as_flagged`) | none |
| `nj.nj_1040.age_65_from_federal_flag` | NJ, 2023-2025, when `filer_65_or_older` is set, or `spouse_65_or_older` on a Married/Joint return: the federal flag is taken as NJ age 65 by December 31 (NJ-1040 line 7, born 1958 or earlier for 2023, 1959 for 2024, 1960 for 2025), so a person born January 1 of 1959, 1960 or 1961 (2023, 2024, 2025) qualifies federally but not for NJ and the exemption is $1,000 too high | OTS and graph (`federal_flag`) | a birth-year input (not yet an input) |
| `nj.nj_1040.line_15.federal_wages` | NJ, every year, with nonzero `w2_income` (on graph, while `state_facts.NJ.state_wages` is absent): line 15 is federal W-2 box 1, so retirement contributions New Jersey taxes (plans other than 401(k)) and cafeteria plan amounts are missing | OTS and graph (`w2_box_1`) | `state_facts.NJ.state_wages` (graph) |
| `nj.nj_1040.line_19.federal_gains` | NJ, every year, with a nonzero `short_term_capital_gains` or `long_term_capital_gains`: line 19 is the federal figure as given, so a federal capital loss carryover (New Jersey allows none) and NJ basis differences are not adjusted | OTS and graph (`federal_figures`) | Schedule NJ-DOP inputs (not yet an input) |
| `nj.nj_1040.line_41.property_tax_deduction_not_claimed` | NJ graph returns, 2024–2025, without `state_facts.NJ(property_tax_deduction=...)`: no input carries property taxes or rent, so line 41 is zero, as for a filer taking the $50 credit or not eligible; an eligible filer for whom the deduction is the greater benefit owes less | graph (`0`); OTS NJ also computes no line 41 but does not report it | `state_facts.NJ.property_tax_deduction` |
| `ny.it201.city_resident_tax_not_included` | Every NY return, 2018-2025: `state_total_tax` is IT-201 line 46, New York State tax only; New York City resident tax (about 3.1% to 3.9% of taxable income) and the Yonkers surcharge are not computed | OTS and graph (`not_included`) | a residence fact and the city computation, tenforty-s48h.96 (not yet an input) |
| `ny.it201.line_21.no_414h_contributions` | NY returns with nonzero `w2_income` that do not supply `state_facts.NY(public_employee_414h_contributions=...)`: IT-201 line 21 is 0 | OTS (no input) and graph 2024-2025 (`0`) | `state_facts.NY.public_employee_414h_contributions` on graph |
| `ny.household_credit.separate_spouse_not_supplied` | NY Married/Sep, 2024-2025, without the spouse facts: no household credit | graph | `state_facts.NY(spouse_federal_agi=..., spouse_dependents=...)` |
| `federal.itemized_deductions.legacy_amt` | Any return whose Form 1040 itemized with a nonzero deprecated `itemized_deductions` (`state` is null) | OTS (`added_back`) and graph (`allowed`) | `federal_itemized` ([Itemized deductions](itemized-deductions.md)) |

## Batch columns

`evaluate_returns` frames have two metadata columns:

- `state_facts` is a `String` column in signature order. It holds the canonical
  JSON of the model for the row's state: its state and the fields you set,
  with `False` kept and nothing defaulted. Rows with no model, or whose model
  sets no field, get null. It echoes the request and is kept on failed rows,
  but it is not proof the fact was used; a status-inapplicable row still shows
  it.
- `assumptions` is a `List(String)` column after the numeric outputs.

Canonical JSON means sorted keys, compact separators, UTF-8 and no NaN. It is
a deterministic project serialization, not an RFC 8785 claim.
