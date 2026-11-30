module MSObligations
  ( taxpayerAgiDescription,
    spouseAgiDescription,
    agiSource,
    headOfFamilyDescription,
    headOfFamilySource,
    headOfFamilyBaseline,
    uncommonHeadOfFamily,
    declareMSObligations,
  )
where

import Data.Text (Text)
import TenForty

taxpayerAgiDescription, spouseAgiDescription, agiSource, headOfFamilyDescription, headOfFamilySource, uncommonHeadOfFamily :: Text
taxpayerAgiDescription = "Taxpayer Column A. Actual Mississippi Form 80-105 line-13 AGI from the corresponding page-2 line-66 column, before deductions and exemptions, for a full-year joint or combined return. Finite signed whole dollars; explicit 0 is supplied, None is missing. Both taxpayer and spouse AGIs are required and used exactly. Neither column is inferred from household rounding. The sum is validated against the household entries within their source-derived per-entry rounding bound. The computation chooses the exact minimum lawful deduction/exemption allocation (2024/2025 instructions pp. 5/7). No default or assumption is used."
spouseAgiDescription = "Spouse Column B. Actual Mississippi Form 80-105 line-13 AGI from the corresponding page-2 line-66 column, before deductions and exemptions, for a full-year joint or combined return. Finite signed whole dollars; explicit 0 is supplied, None is missing. Both taxpayer and spouse AGIs are required and used exactly. Neither column is inferred from household rounding. The sum is validated against the household entries within their source-derived per-entry rounding bound. The computation chooses the exact minimum lawful deduction/exemption allocation (2024/2025 instructions pp. 5/7). No default or assumption is used."
agiSource = "Mississippi Form 80-105 page 2 and Form 80-100 instructions pp. 5-7, 2024 and 2025; docs/validation/derivations/ms-pr447-review-independent.md"
headOfFamilyDescription = "For federal Head_of_House or qualifying surviving spouse (Widow(er)), True asserts all Mississippi Head of Family conditions: maintaining the household and an actual federally qualifying dependent residing there for the required year. True selects MS Head of Family and requires num_dependents >= 1. False computes MS Single amounts; it does not certify lawful Single status. Still-married federal HoH filers may need an MS married return and prepared state handling instead. MS married HoF requires living apart from the spouse all year, not only the federal last-six-month test. Head_of_House has the documented resident-dependent baseline True when this fact is absent; a parent living elsewhere is a special circumstance supplied as False. No assumption is recorded for that baseline. Federal QSS or a positive dependent count alone never establishes QSS qualification. None is missing and refused for QSS. No dependent is synthesized."
headOfFamilySource = "MS Form 80-100 pp. 5-6; IRS QSS condition 2; docs/validation/derivations/ms-pr447-review-independent.md"
uncommonHeadOfFamily = "A qualifying parent who lives elsewhere is an uncommon federal Head of Household exception; supply False when this exception applies."

headOfFamilyBaseline :: Bool
headOfFamilyBaseline = True

declareMSObligations :: FormBuilder ()
declareMSObligations = do
  publicOutput "state_adjusted_gross_income" "L13"
  publicOutput "state_taxable_income" "L16"
  publicOutput "state_total_tax" "L21"
  rejects "ms_prepared_aggregate" ["other-schedule-1-income", "state-adjustment", "dependent-exemption-amount", "itemized-deductions", "state-and-local-taxes"] "MS cannot lower these natural aggregates to clean Mississippi form lines. Use prepared raw MS form inputs for those amounts."
  planningNeedsOwner "ms_perturbation_ownership" [MarriedJoint] ["wages", "taxable-interest", "ordinary-dividends", "qualified-dividends", "short-term-gain", "long-term-gain", "business-income", "rental-income", "other-schedule-1-income"] "MS MFJ state/total-tax income derivatives and solves need to know which spouse owns the hypothetical change; the two fixed AGI facts do not identify that owner. Explicit federal-only outputs are supported."
  requireThat (Require "ms_head_of_family_dependent" [HeadOfHousehold, QualifyingWidow] [] ["HeadOfFamilyEligible"] [LessEqual (IntegerLiteral 1) (IntegerLine "Dependents")] "MS Head of Family requires num_dependents >= 1")
  let columns = IntegerSum [IntegerLine "TaxpayerAGI", IntegerLine "SpouseAGI"]
      reference = IntegerLine "L66"
      bound = IntegerLine "AGIConsistencyBound"
  requireThat (Require "ms_agi_fact_consistency" [MarriedJoint] ["TaxpayerAGI", "SpouseAGI"] [] [LessEqual (IntegerDifference columns reference) bound, LessEqual (IntegerDifference reference columns) bound] "MS line-13 AGI facts are inconsistent with the household entries' rounding bound. Supply both actual whole-dollar columns.")
