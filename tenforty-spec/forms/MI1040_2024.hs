{-# LANGUAGE OverloadedStrings #-}

module MI1040_2024
  ( mi1040_2024,
  )
where

import FormRefs
import TablesMI2024
import TenForty

mi1040_2024 :: Either FormError Form
mi1040_2024 = form "mi_1040" 2024 $ do
  -- Every entry is a whole dollar, 50 cents rounding up (book page 5,
  -- https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040-Instructions.pdf).

  -- Line 7: Federal adjusted gross income (imported from US 1040)
  let federalAgi = importForm us1040L11
  l7 <- keyOutput "L7" "federal_agi" "Federal adjusted gross income" (roundE federalAgi)

  -- Line 8: Additions to federal AGI (from Michigan Schedule 1)
  -- Includes: interest from non-MI state/local bonds, losses from out-of-state
  -- businesses/partnerships/S-corps, federal NOL deduction, etc.
  l8 <- rawFact DollarsUnit "L8" "mi_additions" "Additions to federal AGI (from Schedule 1)"

  -- Line 9: Total (federal AGI + additions)
  l9 <-
    interior "L9" "total_with_additions" $
      l7 .+. roundE l8

  -- Line 10: Subtractions from federal AGI (from Michigan Schedule 1)
  -- Includes: U.S. government obligations interest, military pay, unemployment
  -- benefits, pension/retirement benefits (phased out 2023-2026), etc.
  l10 <- stateFact DollarsUnit "L10" "subtractions" "MI-1040 line 13, \"Subtractions from Schedule 1, line 31\": the TOTAL of every Schedule 1 subtraction, not the age-based Michigan Standard Deduction (Schedule 1 line 26) alone" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040-Instructions.pdf"

  -- Line 11: Michigan adjusted gross income
  l11 <-
    keyOutput "L11" "mi_agi" "Michigan adjusted gross income" $
      l9 `subtractNotBelowZero` roundE l10

  -- Line 12: exemptions, the form's line 15. $5,600 for the filer, the spouse on
  -- a joint return and each dependent (line 9a; federal head of household and
  -- qualifying surviving spouse file as single). The special exemptions on
  -- lines 9b-9e (blind, disabled, veteran, stillbirth, claimed as a
  -- dependent) have no natural input; "total_exemptions" is instead a raw TOTAL
  -- that replaces the computed amount when larger.
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents on MI-1040 line 9a"
  explicitExemptions <- rawFact DollarsUnit "L12" "total_exemptions" "Total Michigan exemptions, replacing the computed amount when larger"
  let persons = byStatusE (fmap lit (byStatus 1 2 1 1 1)) .+. asDollars dependents
  computedExemptions <-
    interior "ComputedExemptions" "computed_exemptions" $
      persons .*. (lit miExemption2024 ./. dollars 1)
  l12 <-
    interior "L12_total" "exemptions" $
      greaterOf computedExemptions (roundE explicitExemptions)

  -- Line 13: Michigan taxable income
  l13 <-
    keyOutput "L13" "mi_taxable_income" "Michigan taxable income" $
      l11 `subtractNotBelowZero` l12

  -- Line 14: Michigan income tax (flat 4.25% rate)
  l14 <-
    keyOutput "L14" "mi_income_tax" "Michigan income tax" $
      roundE (l13 .*. rate miTaxRate2024)

  -- Line 15: Credits (various Michigan credits)
  l15 <- rawFact DollarsUnit "L15" "mi_credits" "Total Michigan nonrefundable credits"

  -- Line 16: Tax after credits
  l16 <-
    interior "L16" "tax_after_credits" $
      l14 `subtractNotBelowZero` roundE l15

  -- Line 17: Use tax
  l17 <- rawFact DollarsUnit "L17" "use_tax" "Michigan use tax"

  -- Line 18: Total tax
  l18 <-
    keyOutput "L18" "mi_total_tax" "Total Michigan tax" $
      l16 .+. roundE l17

  -- Line 19: Withholding
  l19 <- rawFact DollarsUnit "L19" "mi_withholding" "Michigan income tax withheld"

  -- Line 20: Estimated payments
  l20 <- rawFact DollarsUnit "L20" "estimated_payments" "Estimated tax payments"

  -- Line 21: Total payments
  l21 <-
    interior "L21" "total_payments" $
      roundE l19 .+. roundE l20

  -- Line 22: Refundable credits
  l22 <- rawFact DollarsUnit "L22" "refundable_credits" "Total Michigan refundable credits"

  -- Line 23: Total payments and refundable credits
  l23 <-
    keyOutput "L23" "total_payments_credits" "Total payments and credits" $
      l21 .+. roundE l22

  -- Refund or amount owed
  _refund <-
    keyOutput "L24" "refund" "Overpayment/Refund" $
      l23 `excessOf` l18

  _amountOwed <-
    keyOutput "L25" "amount_owed" "Amount you owe" $
      l18 `subtractNotBelowZero` l23

  declare (NonnegativePublicAmount "subtractions")
  declare (RequiredWhen "subtractions" "state.age_65.subtractions" ["filer-age-65", "spouse-age-65"] False "Michigan's age-based deduction (Schedule 1 line 26) starts at 67 and depends on birth date, so the age-65 flags cannot decide it.")
  publicOutput "state_adjusted_gross_income" "L11"
  publicOutput "state_taxable_income" "L13"
  publicOutput "state_total_tax" "L18"

  outputs
    [ "L7",
      "L11",
      "L13",
      "L14",
      "L18",
      "L23",
      "L24",
      "L25"
    ]
