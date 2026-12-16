{-# LANGUAGE OverloadedStrings #-}

module OHIT1040_2025
  ( ohIT1040_2025,
  )
where

import FormRefs
import OHIT1040Facts
import TablesOH2025
import TenForty

ohIT1040_2025 :: Either FormError Form
ohIT1040_2025 = form "oh_it1040" 2025 $ do
  defineTable ohioBracketsTable2025

  -- Line 1: Federal Adjusted Gross Income (imported from US 1040)
  let federalAgi = importForm us1040L11
  l1 <- keyOutput "L1" "federal_agi" "Federal adjusted gross income" (roundE federalAgi)

  -- Line 2: Additions to federal AGI (from Schedule of Adjustments)
  l2 <- rawFact DollarsUnit "L2" "oh_additions" "Ohio additions to federal AGI"

  -- Line 3: Deductions from federal AGI (from Schedule of Adjustments)
  l3 <- rawFact DollarsUnit "L3" "oh_deductions" "Ohio deductions from federal AGI"

  -- Schedule of Business Income (2025 IT 1040 bundle and instructions
  -- pp.26-27). Line 10, total business income, is Schedule C net profit or
  -- loss; lines 1 and 3 to 9 arrive as one signed amount. The deduction, line 13, is
  -- part of IT 1040 line 2b.
  l5a <- factFor DollarsUnit "L5a" "business_income" "business-income" allFilingStatuses [Python, Browser, Raw] "Total business income (Schedule of Business Income line 10)"
  otherBusiness <- stateFact DollarsUnit "OtherBusinessIncome" "other_business_income" otherBusinessIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False businessIncomeSource
  declare (RequiredWhen "other_business_income" "state.oh.rental_business_income" ["rental-income"] False rentalRequirement)
  businessInAgi <-
    interior "BusinessInAgi" "business_income_in_agi" $
      max0 (minE (roundE l5a .+. roundE otherBusiness) l1)
  businessDeduction <-
    interior "BusinessDeduction" "business_income_deduction" $
      minE businessInAgi (byStatusE (fmap lit (byStatus 250000 250000 125000 250000 250000)))

  -- Line 4: Ohio Adjusted Gross Income
  l4 <-
    keyOutput "L4" "oh_agi" "Ohio adjusted gross income" $
      (l1 .+. roundE l2) `subtractNotBelowZero` (roundE l3 .+. businessDeduction)

  -- Modified AGI, which sets the exemption amount and the credit limits, adds
  -- the deduction back (instructions p.8).
  magi <- interior "MAGI" "modified_agi" $ l4 .+. businessDeduction

  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Total dependent exemption count"
  exemptionCount <-
    interior "ExemptionCount" "exemption_count" $
      max0 (roundE (asDollars dependents)) .+. byStatusE (fmap lit (byStatus 1 2 1 1 1))
  let exemptionAmount =
        foldr
          (\(ceiling, amount) rest -> ifGte (lit ceiling) magi (lit amount) rest)
          (dollars 1900)
          (take 2 ohioPersonalExemption2025)
  l8 <-
    keyOutput "L8" "personal_exemptions" "MAGI-based personal and dependent exemptions" $
      ifGte magi (dollars 750000) (dollars 0) (exemptionCount .*. (exemptionAmount ./. dollars 1))

  -- IT 1040 line 5, the income tax base; line 6, taxable business income
  -- (Schedule of Business Income line 15); line 7, nonbusiness income.
  taxBase <-
    keyOutput "L5" "oh_income_tax_base" "Ohio income tax base (IT 1040 line 5)" $
      l4 `subtractNotBelowZero` l8
  taxableBusiness <-
    interior "TaxableBusiness" "taxable_business_income" $
      minE (businessInAgi `subtractNotBelowZero` businessDeduction) taxBase
  l9 <-
    keyOutput "L9" "oh_taxable_nonbusiness_income" "Ohio taxable nonbusiness income" $
      taxBase `subtractNotBelowZero` taxableBusiness

  -- Line 10: Ohio nonbusiness income tax (from tax rate schedule)
  -- Base tax of $342 applies to income above $26,050 (2025)
  ohBaseTax <-
    interior "oh_base_tax" "ohio_base_tax" $
      ifPos (l9 .-. dollars 26050) (dollars 342) (dollars 0)

  l10 <-
    keyOutput "L10" "oh_nonbusiness_tax" "Ohio nonbusiness income tax" $
      roundE $
        ifPos
          (l9 .-. dollars 100000)
          (dollars 2394.32 .+. ((l9 .-. dollars 100000) .*. bracketRateAt ohioBracketsTable2025 l9))
          (bracketTax "oh_brackets_2025" l9 .+. ohBaseTax)

  -- Line 11: business income tax, 3% of taxable business income (IT 1040
  -- line 8b)
  l11 <-
    interior "L11" "oh_business_tax" $
      roundE (taxableBusiness .*. rate 0.03)

  -- Line 12: Total Ohio income tax
  l12 <-
    keyOutput "L12" "oh_total_tax" "Total Ohio income tax" $
      l10 .+. l11

  exemptionCredit <-
    interior "ExemptionCredit" "exemption_credit" $
      ifNeg (magi .-. l8 .-. dollars 30000) (exemptionCount .*. rate 20) (dollars 0)
  -- Schedule of Credits line 4: $50 per return for a filer 65 or older (either
  -- spouse on a joint return) with MAGI less exemptions under $100,000
  -- (instructions p.28, R.C. 5747.055(F)). Line 4 is among lines 2 through 8,
  -- so it also reduces the joint filing credit's base.
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer 65 or older"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Spouse 65 or older (joint return)"
  let fifty = dollars 50
      anyoneAged =
        byStatusE $
          byStatus
            (ifTrue filer65 fifty (dollars 0))
            (ifTrue filer65 fifty (ifTrue spouse65 fifty (dollars 0)))
            (ifTrue filer65 fifty (dollars 0))
            (ifTrue filer65 fifty (dollars 0))
            (ifTrue filer65 fifty (dollars 0))
  seniorCredit <-
    interior "SeniorCredit" "age_65_credit" $
      ifNeg (magi .-. l8 .-. dollars 100000) anyoneAged (dollars 0)
  -- The joint filing credit (Schedule of Credits line 12) needs each
  -- spouse to have $500 of qualifying income; the filer states whether both do.
  bothQualify <- stateFact BoolUnit "SpousesBothQualify" "spouses_both_have_qualifying_income" qualifyingIncomeDescription [(MarriedJoint, Required)] False jointFilingCreditSource
  priorJointCredits <- rawFact DollarsUnit "PreJointCredits" "pre_joint_credits" "Other Schedule of Credits lines 2 through 8"
  let jointCreditBase = l12 `subtractNotBelowZero` sumOf [exemptionCredit, seniorCredit, roundE priorJointCredits]
      jointCreditRate =
        ifPos (magi .-. l8 .-. dollars 75000) (rate 0.05) $
          ifPos (magi .-. l8 .-. dollars 50000) (rate 0.10) $
            ifPos (magi .-. l8 .-. dollars 25000) (rate 0.15) (rate 0.20)
      jointCredit = minE (dollars 650) (roundE (jointCreditBase .*. jointCreditRate))
      eligibleJointCredit = ifTrue bothQualify jointCredit (dollars 0)
  l13 <-
    keyOutput "L13" "joint_filing_credit" "Joint filing credit" $
      byStatusE $
        byStatus (dollars 0) (ifNeg (magi .-. dollars 750000) eligibleJointCredit (dollars 0)) (dollars 0) (dollars 0) (dollars 0)

  -- Line 14: Lump sum retirement credit (from Schedule of Credits)
  l14 <- rawFact DollarsUnit "L14" "lump_sum_retirement_credit" "Lump sum retirement credit"

  -- Line 15: Senior citizen credit (from Schedule of Credits)
  l15 <- rawFact DollarsUnit "L15" "senior_citizen_credit" "Senior citizen credit"

  -- Line 16: Child care credit (from IT RC)
  l16 <- rawFact DollarsUnit "L16" "child_care_credit" "Child care credit"

  -- Line 17: Displaced worker training credit
  l17 <- rawFact DollarsUnit "L17" "displaced_worker_credit" "Displaced worker training credit"

  -- Line 18: Campaign contribution credit
  l18 <- rawFact DollarsUnit "L18" "campaign_contribution_credit" "Campaign contribution credit"

  -- Line 19: Opportunity Zone investment credit
  l19 <- rawFact DollarsUnit "L19" "opportunity_zone_credit" "Opportunity Zone investment credit"

  -- Line 20: Other nonrefundable credits
  l20 <- rawFact DollarsUnit "L20" "other_nonrefundable_credits" "Other nonrefundable credits"

  -- Line 21: Total credits
  l21 <-
    interior "L21" "total_credits" $
      sumOf [exemptionCredit, seniorCredit, roundE priorJointCredits, l13, roundE l14, roundE l15, roundE l16, roundE l17, roundE l18, roundE l19, roundE l20]

  -- Line 22: Tax after credits
  l22 <-
    interior "L22" "tax_after_credits" $
      l12 `subtractNotBelowZero` l21

  -- Line 23: Use tax
  l23 <- rawFact DollarsUnit "L23" "use_tax" "Use tax"

  -- Line 24: School district income tax (from SD 100)
  l24 <- rawFact DollarsUnit "L24" "school_district_tax" "School district income tax"

  -- Line 25: Total tax liability
  l25 <-
    keyOutput "L25" "total_tax_liability" "Total tax liability" $
      sumOf [l22, l23, l24]

  -- Line 26: Ohio income tax withheld
  l26 <- rawFact DollarsUnit "L26" "oh_tax_withheld" "Ohio income tax withheld"

  -- Line 27: Estimated payments
  l27 <- rawFact DollarsUnit "L27" "estimated_payments" "Estimated payments"

  -- Line 28: Extension payment
  l28 <- rawFact DollarsUnit "L28" "extension_payment" "Payment with extension"

  -- Line 29: Pass-through entity withholding
  l29 <- rawFact DollarsUnit "L29" "pte_withholding" "Pass-through entity withholding"

  -- Line 30: Other refundable credits
  l30 <- rawFact DollarsUnit "L30" "other_refundable_credits" "Other refundable credits"

  -- Line 31: Total payments and refundable credits
  l31 <-
    keyOutput "L31" "total_payments" "Total payments and refundable credits" $
      sumOf [l26, l27, l28, l29, l30]

  -- Line 32: Amount owed
  _amountOwed <-
    keyOutput "L32" "amount_owed" "Amount you owe" $
      l25 `subtractNotBelowZero` l31

  -- Line 33: Overpayment/refund
  _overpayment <-
    keyOutput "L33" "overpayment" "Overpayment" $
      l31 `excessOf` l25

  -- The rate-schedule bracket that holds l9, as tax per dollar: the
  -- same table as the tax, with a threshold amount in the lower bracket.
  _ <-
    keyOutput "L9BracketRate" "oh_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. bracketRateAt ohioBracketsTable2025 l9

  publicOutput "state_adjusted_gross_income" "L4"
  publicOutput "state_taxable_income" "L5"
  publicOutput "state_tax_bracket" "L9BracketRate"
  publicOutput "state_total_tax" "L25"

  outputs
    [ "L9BracketRate",
      "L5",
      "L1",
      "L4",
      "L8",
      "L9",
      "L10",
      "L12",
      "L13",
      "L25",
      "L31",
      "L32",
      "L33"
    ]
