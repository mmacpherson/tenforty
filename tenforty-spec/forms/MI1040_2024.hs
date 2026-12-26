{-# LANGUAGE OverloadedStrings #-}

module MI1040_2024
  ( mi1040_2024,
  )
where

import Data.Text (Text)
import FormRefs
import ReportedAssumptions
import TablesMI2024
import TenForty

miSource :: Text
miSource = "https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040-Instructions.pdf"

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Michigan taxes: interest and dividends from obligations of states other than Michigan and their political subdivisions, less related expenses not deductible federally (Schedule 1 line 1). Interest from Michigan bonds stays exempt. Added on Schedule 1 line 1. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which bonds paid it. 0 is allowed; at most tax_exempt_interest."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that Michigan taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. Michigan starts from federal adjusted gross income, so other income stays taxed unless Schedule 1 subtracts it. Leave out the parts Schedule 1 subtracts: taxable Social Security benefits (line 14), Michigan state and city income tax refunds and homestead property tax credit refunds (line 16), military and railroad retirement benefits (line 11), and qualifying retirement and pension benefits (line 27, Form 4884). Unemployment benefits, lottery winnings and other states' income tax refunds are taxed and belong in this amount. The rest of a positive schedule_1_income is subtracted on MI-1040 line 13; do not count it again in state_facts.MI.subtractions. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say what it holds."

subtractionsDescription :: Text
subtractionsDescription =
  "MI-1040 line 13, \"Subtractions from Schedule 1, line 31\", less the part of a positive schedule_1_income that is not taxable_other_income, which tenforty subtracts itself: leave that part out, or it is subtracted twice. Everything else on Schedule 1 lines 10-30 belongs here, including income from U.S. government obligations inside taxable_interest or ordinary_dividends (line 10) and the age-based Michigan Standard Deduction or retirement and pension deduction (lines 25-27). Supplying it, 0 included, states that Schedule 1 subtractions are complete, which ends the mi.schedule_1.line_10.us_obligation_interest_taxed record. Required when filer_65_or_older or spouse_65_or_older is set. Zero if absent."

mi1040_2024 :: Either FormError Form
mi1040_2024 = form "mi_1040" 2024 $ do
  michiganReportedAssumptions
  -- Every entry is a whole dollar, 50 cents rounding up (book page 5,
  -- https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040-Instructions.pdf).

  -- Line 7: Federal adjusted gross income (imported from US 1040)
  let federalAgi = importForm us1040L11
  l7 <- keyOutput "L7" "federal_agi" "Federal adjusted gross income" (roundE federalAgi)

  -- Line 8: Additions to federal AGI (from Michigan Schedule 1)
  -- Includes: interest from non-MI state/local bonds, losses from out-of-state
  -- businesses/partnerships/S-corps, federal NOL deduction, etc.
  l8 <- rawFact DollarsUnit "L8" "mi_additions" "Additions to federal AGI (from Schedule 1)"

  -- Schedule 1 line 1: interest from other states' bonds that the federal
  -- return excludes; Michigan bonds stay exempt (book, Schedule 1 line 1).
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "S1L1TaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False miSource
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "S1L1TaxableExemptRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  s1l1 <- interior "S1L1" "other_state_obligation_interest" (smallerOf taxableExemptRounded exemptRounded)

  -- Schedule 1 line 2: the federal deduction for self-employment tax is added
  -- back ("Michigan residents enter the deduction taken for self-employment
  -- tax on your federal return", book, Schedule 1 line 2).
  s1l2 <- interior "S1L2" "self_employment_tax_deduction" (roundE (importForm usScheduleSeL11 .+. importForm usScheduleSeBL11))

  -- Line 9: Total (federal AGI + additions)
  l9 <-
    interior "L9" "total_with_additions" $
      sumOf [l7, s1l1, s1l2, roundE l8]

  -- Line 10: Subtractions from federal AGI (from Michigan Schedule 1)
  -- Includes: U.S. government obligations interest, military pay, unemployment
  -- benefits, pension/retirement benefits (phased out 2023-2026), etc.
  l10 <- stateFact DollarsUnit "L10" "subtractions" subtractionsDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False miSource

  -- Federal Schedule 1 other income stays in Michigan income except what
  -- Schedule 1 subtracts (Social Security, Michigan refunds, retirement
  -- benefits); the filer states the taxed part.
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False miSource
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  otherExempt <- interior "Schedule1IncomeExempt" "schedule_1_income_exempt" (otherPositive `subtractNotBelowZero` taxableOtherRounded)
  totalSubtractions <- interior "L10_total" "total_subtractions" (roundE l10 .+. otherExempt)

  -- Line 11: Michigan adjusted gross income
  l11 <-
    keyOutput "L11" "mi_agi" "Michigan adjusted gross income" $
      l9 `subtractNotBelowZero` totalSubtractions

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
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Michigan taxes (interest from other states' bonds, Schedule 1 line 1), which the federal amount does not identify. Michigan bonds stay exempt.")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Michigan taxes: Schedule 1 subtracts taxable Social Security (line 14), Michigan income tax refunds (line 16) and qualifying retirement benefits (lines 11 and 27), but not unemployment or other states' refunds, and the federal aggregate does not identify them.")
  requireThat (Require "mi_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "S1L1TaxableExemptRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.MI.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "mi_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.MI.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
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
