{-# LANGUAGE OverloadedStrings #-}

module INFormIT40_2024
  ( inFormIT40_2024,
  )
where

import FormRefs
import TablesIN2024
import TenForty

inFormIT40_2024 :: Either FormError Form
inFormIT40_2024 = form "in_it40" 2024 $ do
  -- Line 1: Federal Adjusted Gross Income (from US 1040 Line 11)
  let federalAgi = importForm us1040L11
  l1 <-
    keyOutput "L1" "federal_agi" "Federal adjusted gross income" $
      roundE federalAgi

  -- Line 2: Indiana add-backs (from Schedule 1)
  l2 <- rawFact DollarsUnit "L2" "in_add_backs" "Indiana add-backs to income"

  -- Line 3: Subtotal
  l3 <-
    interior "L3" "subtotal_with_addbacks" $
      l1 .+. roundE l2

  -- Line 4: Indiana deductions (from Schedule 2)
  l4 <- rawFact DollarsUnit "L4" "in_deductions" "Indiana deductions from income"

  -- Line 5: Income after deductions
  l5 <-
    interior "L5" "income_after_deductions" $
      l3 `subtractNotBelowZero` roundE l4

  -- Line 6: Schedule 3 line 7 (https://forms.in.gov/Download.aspx?id=16354;
  -- booklet https://forms.in.gov/Download.aspx?id=16379, printed pp.24-25).
  -- Computed here: line 1 ($2,000 MFJ, otherwise $1,000), line 2 per
  -- dependent, line 3 per qualifying child (doubled the first year), lines 4
  -- and 5 for age 65+. The blind (line 4) and adopted-child (line 6) amounts
  -- have no input. The "exemption_amount" input is instead the TOTAL of lines
  -- 1-6, which replaces the computed amounts when larger.
  exemptionTotal <- factFor DollarsUnit "L6" "exemption_amount" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total Schedule 3 line 7 exemption dollars, instead of num_dependents"
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer age-65 exemption box"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Spouse age-65 exemption box (MFJ only)"
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Schedule IN-DEP dependents (Box 5)"
  let countFact lid field description =
        stateFact CountUnit lid field description [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://forms.in.gov/Download.aspx?id=16379"
  additionalChildren <-
    countFact "AdditionalChildren" "additional_exemption_children" "Dependent children who qualify for the Schedule 3 line 3 additional exemption: your child, stepchild, foster child or child under your legal guardianship, under 19 at year end or a full-time student under 24 (Schedule IN-DEP Box E)"
  firstTimeChildren <-
    countFact "FirstTimeChildren" "first_time_additional_exemption_children" "Of those children, how many are claimed for the additional exemption for the first time (Schedule IN-DEP Box F), which doubles it for that year"
  let seniorLimit = byStatusE (fmap lit (byStatus inSeniorAgiLimit2024 inSeniorAgiLimit2024 inSeniorAgiLimitSeparate2024 inSeniorAgiLimit2024 inSeniorAgiLimit2024))
      perAgedPerson =
        lit inAgeExemption2024
          .+. ifPos (seniorLimit .-. l1) (lit inSeniorExemption2024) (dollars 0)
      filerAge = ifTrue filer65 perAgedPerson (dollars 0)
      spouseAge =
        byStatusE $
          byStatus (dollars 0) (ifTrue spouse65 perAgedPerson (dollars 0)) (dollars 0) (dollars 0) (dollars 0)
  mandatoryExemptions <-
    interior "MandatoryExemptions" "mandatory_exemptions" $
      sumOf
        [ byStatusE (fmap lit (byStatus inPersonalExemption2024 (2 * inPersonalExemption2024) inPersonalExemption2024 inPersonalExemption2024 inPersonalExemption2024)),
          filerAge,
          spouseAge,
          asDollars dependents .*. (lit inPersonalExemption2024 ./. dollars 1),
          asDollars additionalChildren .*. (lit inAdditionalChildExemption2024 ./. dollars 1),
          asDollars firstTimeChildren .*. (lit inAdditionalChildExemption2024 ./. dollars 1)
        ]
  l6 <-
    interior "L6_total" "total_exemptions" $
      greaterOf mandatoryExemptions (roundE exemptionTotal)

  -- Line 7: Indiana Adjusted Gross Income
  l7 <-
    keyOutput "L7" "in_agi" "Indiana adjusted gross income" $
      l5 `subtractNotBelowZero` l6

  -- Line 8: State adjusted gross income tax, line 7 x 3.05%
  -- (https://forms.in.gov/Download.aspx?id=16344, line 8).
  l8 <-
    keyOutput "L8" "in_state_tax" "Indiana state adjusted gross income tax" $
      roundE (l7 .*. rate inTaxRate2024)

  -- Line 9: County tax from Schedule CT-40 (pre-calculated)
  l9 <- rawFact DollarsUnit "L9" "county_tax" "Indiana county tax"

  -- Line 10: Total Indiana tax (state + county)
  l10 <-
    keyOutput "L10" "in_total_tax" "Total Indiana tax" $
      l8 .+. roundE l9

  -- Line 11: Nonrefundable credits
  l11 <- rawFact DollarsUnit "L11" "nonrefundable_credits" "Nonrefundable credits"

  -- Line 12: Balance of tax after nonrefundable credits
  l12 <-
    interior "L12" "tax_after_credits" $
      l10 `subtractNotBelowZero` roundE l11

  -- Line 13: Use tax
  l13 <- rawFact DollarsUnit "L13" "use_tax" "Use tax"

  -- Line 14: Total tax due
  l14 <-
    keyOutput "L14" "total_tax_due" "Total tax due" $
      l12 .+. roundE l13

  -- Line 15: Indiana tax withheld
  l15 <- rawFact DollarsUnit "L15" "in_tax_withheld" "Indiana income tax withheld"

  -- Line 16: Estimated tax payments
  l16 <- rawFact DollarsUnit "L16" "estimated_payments" "Estimated tax payments"

  -- Line 17: Extension payment
  l17 <- rawFact DollarsUnit "L17" "extension_payment" "Extension payment"

  -- Line 18: Other payments and refundable credits
  l18 <- rawFact DollarsUnit "L18" "other_payments_credits" "Other payments and refundable credits"

  -- Line 19: Total payments and credits
  l19 <-
    keyOutput "L19" "total_payments" "Total payments and credits" $
      sumOf (map roundE [l15, l16, l17, l18])

  -- Line 20: Refund
  _ <-
    keyOutput "L20" "refund" "Refund" $
      l19 `excessOf` l14

  -- Line 21: Amount owed
  _ <-
    keyOutput "L21" "amount_owed" "Amount you owe" $
      l14 `subtractNotBelowZero` l19

  _ <-
    interior "DependentTotalConflict" "dependent_total_conflict" $
      ifPos (asDollars dependents) (roundE exemptionTotal) (dollars 0)
  requireThat (Require "in_additional_children_are_dependents" allFilingStatuses [] [] [LessEqual (IntegerLine "AdditionalChildren") (IntegerLine "Dependents")] "IN additional_exemption_children cannot exceed num_dependents")
  requireThat (Require "in_first_time_children_qualify" allFilingStatuses [] [] [LessEqual (IntegerLine "FirstTimeChildren") (IntegerLine "AdditionalChildren")] "IN first_time_additional_exemption_children cannot exceed additional_exemption_children")
  requireThat (Require "in_one_dependent_source" allFilingStatuses [] [] [LessEqual (IntegerLine "DependentTotalConflict") (IntegerLiteral 0)] "IN takes dependents either from num_dependents with the two child counts, or as the dependent_exemptions total, not both")
  declare (RequiredWhen "additional_exemption_children" "state.dependents.count" ["dependent-count"] False "IN returns with dependents need the number of children who qualify for the additional exemption.")
  declare (RequiredWhen "first_time_additional_exemption_children" "state.dependents.count" ["dependent-count"] False "IN returns with dependents need the number of children claimed for the additional exemption for the first time.")
  publicOutput "state_adjusted_gross_income" "L7"
  publicOutput "state_taxable_income" "L7"
  publicOutput "state_total_tax" "L8"

  outputs
    [ "L1",
      "L7",
      "L8",
      "L10",
      "L14",
      "L19",
      "L20",
      "L21"
    ]
