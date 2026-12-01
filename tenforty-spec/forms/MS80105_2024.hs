{-# LANGUAGE OverloadedStrings #-}

module MS80105_2024
  ( ms80105_2024,
  )
where

import FormRefs
import MSObligations
import TablesMS2024
import TenForty

ms80105_2024 :: Either FormError Form
ms80105_2024 = form "ms_80105" 2024 $ do
  -- Form 80-100 pp. 10-14: round each page-2 entry before the sums.
  wages <- fact DollarsUnit "L38" "wages" "wages" "Mississippi taxable wages"
  business <- fact DollarsUnit "L39" "business_income" "business-income" "Mississippi net business income or loss"
  capital <- interior "L40" "capital_gain_loss" (roundE (importForm usScheduleDL21))
  rental <- fact DollarsUnit "L41" "rental_income" "rental-income" "Mississippi rental and Schedule E income or loss"
  farm <- rawFact DollarsUnit "L42" "farm_income" "Prepared Mississippi farm income or loss"
  interest <- fact DollarsUnit "L43" "interest_income" "taxable-interest" "Mississippi taxable interest"
  dividends <- fact DollarsUnit "L44" "dividend_income" "ordinary-dividends" "Total Mississippi dividends including the qualified subset"
  alimonyReceived <- rawFact DollarsUnit "L45" "alimony_received" "Prepared taxable alimony received"
  pensions <- rawFact DollarsUnit "L46" "taxable_pensions" "Prepared Mississippi taxable pension distributions"
  unemployment <- rawFact DollarsUnit "L47" "unemployment" "Prepared taxable unemployment compensation"
  otherIncome <- rawFact DollarsUnit "L48" "other_income" "Prepared Mississippi Schedule N income or loss"
  let naturalIncomeEntries = [wages, business, capital, rental, interest, dividends]
      preparedIncomeEntries = [farm, alimonyReceived, pensions, unemployment, otherIncome]
  totalIncome <- interior "L49" "total_income" (sumOf (fmap roundE (naturalIncomeEntries ++ preparedIncomeEntries)))
  l50 <- rawFact DollarsUnit "L50" "ira" "Prepared IRA deduction"
  l51 <- rawFact DollarsUnit "L51" "sep_simple" "Prepared SEP SIMPLE and qualified-plan deduction"
  l52 <- rawFact DollarsUnit "L52" "savings_penalty" "Prepared early savings withdrawal penalty"
  l53 <- rawFact DollarsUnit "L53" "alimony" "Prepared qualifying alimony paid"
  l54 <- rawFact DollarsUnit "L54" "moving" "Prepared qualifying moving expenses"
  l55 <- rawFact DollarsUnit "L55" "reserve_pay" "Prepared National Guard or reserve pay exclusion"
  l56 <- rawFact DollarsUnit "L56" "mpact" "Prepared MPACT deduction"
  l57 <- rawFact DollarsUnit "L57" "macs" "Prepared MACS deduction"
  l58 <- rawFact DollarsUnit "L58" "se_health" "Prepared self-employed health insurance deduction"
  l59 <- rawFact DollarsUnit "L59" "hsa" "Prepared health savings account deduction"
  l60 <- rawFact DollarsUnit "L60" "catastrophe" "Prepared catastrophe savings deduction"
  l62 <- rawFact DollarsUnit "L62" "first_home" "Prepared first-home savings deduction"
  l63 <- rawFact DollarsUnit "L63" "agricultural_disaster" "Prepared agricultural disaster adjustment"
  l64 <- rawFact DollarsUnit "L64" "able" "Prepared ABLE adjustment"
  l61 <- interior "L61" "self_employment_tax_deduction" (roundE (importForm usScheduleSeL11))
  totalAdjustments <- interior "L65" "total_adjustments" (sumOf (fmap roundE [l50, l51, l52, l53, l54, l55, l56, l57, l58, l59, l60, l61, l62, l63, l64]))
  page2Agi <- interior "L66" "page2_ms_agi" (totalIncome .-. totalAdjustments)
  -- Each two-column rounded entry differs from its household reference by
  -- at most one dollar. This validates facts; it never chooses either AGI.
  _ <- interior "AGIConsistencyBound" "agi_consistency_bound" (dollars (fromIntegral (length naturalIncomeEntries + length [l61])))

  usePreparedAgi <- compatibilityControl "UsePreparedAGI" "use_prepared_agi" "Use prepared raw household MS AGI instead of the page-2 inputs"
  preparedAgi <- rawFact DollarsUnit "PreparedHouseholdAGI" "prepared_household_agi" "Prepared total MS AGI before entry rounding"
  useAgiFacts <- compatibilityControl "UseAGIFacts" "use_agi_facts" "Use both actual whole-dollar line-13 AGI columns"
  taxpayerAgiFact <- stateFact DollarsUnit "TaxpayerAGI" "taxpayer_adjusted_gross_income" taxpayerAgiDescription [(MarriedJoint, Required)] True agiSource (Just "UseAGIFacts")
  spouseAgi <- stateFact DollarsUnit "SpouseAGI" "spouse_adjusted_gross_income" spouseAgiDescription [(MarriedJoint, Required)] True agiSource Nothing
  let householdAgi = ifPos usePreparedAgi preparedAgi page2Agi
      jointOnly value = byStatusE (byStatus (dollars 0) value (dollars 0) (dollars 0) (dollars 0))
  taxpayerAgi <- interior "L13A" "taxpayer_ms_agi" (ifPos (jointOnly useAgiFacts) taxpayerAgiFact (roundE (householdAgi .-. jointOnly spouseAgi)))
  spouseColumnAgi <- interior "L13B" "spouse_ms_agi" (jointOnly (ifPos useAgiFacts spouseAgi (roundE spouseAgi)))
  l13 <- keyOutput "L13" "ms_agi" "Mississippi adjusted gross income" (taxpayerAgi .+. spouseColumnAgi)

  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Total federally claimed dependents"
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer age-65 exemption box"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse age-65 exemption box (married statuses)"
  l10 <- rawFact DollarsUnit "L10" "additional_exemptions" "Prepared total additional exemptions, including any blindness boxes"
  let spouseAgeCount = byStatusE (byStatus (dollars 0) (ifTrue spouse65 (dollars 1) (dollars 0)) (ifTrue spouse65 (dollars 1) (dollars 0)) (dollars 0) (dollars 0))
      additionalCount = sumOf [max0 (roundE (asDollars dependents)), ifTrue filer65 (dollars 1) (dollars 0), spouseAgeCount]
      computedAdditional = lit msAdditionalExemption2024 .*. (additionalCount ./. dollars 1)
  additionalExemptions <- interior "L10Effective" "additional_exemption_amount" (greaterOf computedAdditional (roundE l10))
  headOfFamilyEligible <- stateFact BoolUnit "HeadOfFamilyEligible" "head_of_family_eligible" headOfFamilyDescription [(HeadOfHousehold, SilentBaseline headOfFamilyBaseline headOfFamilySource uncommonHeadOfFamily), (QualifyingWidow, Required)] False headOfFamilySource (Just "UseHeadOfFamilyFact")
  useHeadOfFamilyFact <- compatibilityControl "UseHeadOfFamilyFact" "use_head_of_family_fact" "Use the explicit eligibility fact instead of the HoH resident-dependent baseline"
  let residentDependentBaseline = byStatusE (byStatus (truth False) (truth False) (truth False) (truth headOfFamilyBaseline) (truth False))
      effectiveHeadEligibility = ifPos useHeadOfFamilyFact headOfFamilyEligible residentDependentBaseline
  let exemptionByStatus = (fmap lit msExemption2024) {bsHeadOfHousehold = ifTrue effectiveHeadEligibility (lit (bsHeadOfHousehold msExemption2024)) (lit (bsSingle msExemption2024)), bsQualifyingWidow = ifTrue effectiveHeadEligibility (lit (bsHeadOfHousehold msExemption2024)) (lit (bsSingle msExemption2024))}
  l11 <- interior "L11" "filing_status_exemption" (byStatusE exemptionByStatus)
  l12 <- interior "L12" "total_exemptions" (l11 .+. additionalExemptions)
  l15 <- interior "L15" "exemption_allowance" (l12 .*. byStatusE (fmap rate (byStatus 1 1 0.5 1 1)))

  l14a <- rawFact DollarsUnit "L14a" "itemized_deductions" "Prepared Mississippi itemized deductions"
  let deductionByStatus = (fmap lit msStandardDeduction2024) {bsHeadOfHousehold = ifTrue effectiveHeadEligibility (lit (bsHeadOfHousehold msStandardDeduction2024)) (lit (bsSingle msStandardDeduction2024)), bsQualifyingWidow = ifTrue effectiveHeadEligibility (lit (bsHeadOfHousehold msStandardDeduction2024)) (lit (bsSingle msStandardDeduction2024))}
  standardDeduction <- interior "L14b_std" "standard_deduction" (byStatusE deductionByStatus)
  deductions <- interior "L14b" "deductions" (greaterOf (roundE l14a) standardDeduction)
  allowances <- interior "Allowances" "exemptions_and_deductions" (l15 .+. deductions)
  l16 <- keyOutput "L16" "ms_taxable_income" "Aggregate Mississippi taxable income (not below zero)" (l13 `subtractNotBelowZero` allowances)

  -- Exact minimum over the allocations permitted on pp. 5/7: preserve each
  -- original AGI column's available zero-rate capacity, spending allowances
  -- on the excess first. The archive proves this also handles signed AGIs.
  let threshold = lit msTaxThreshold2024
      zeroRateCapacity = minE threshold (max0 taxpayerAgi) .+. minE threshold (max0 spouseColumnAgi)
      minimumBalance = l16 `subtractNotBelowZero` zeroRateCapacity

  usePrepared <- compatibilityControl "UsePreparedAllocation" "use_prepared_allocation" "Use raw prepared spouse deduction/exemption allocation instead of the lawful minimum"
  spouseDeduction <- rawFact DollarsUnit "PreparedSpouseDeduction" "prepared_spouse_deduction" "Column B deduction from a prepared joint return"
  spouseExemption <- rawFact DollarsUnit "PreparedSpouseExemption" "prepared_spouse_exemption" "Column B exemption from a prepared joint return"
  let preparedTaxpayer = taxpayerAgi .-. (deductions .-. roundE spouseDeduction) .-. (l15 .-. roundE spouseExemption)
      preparedSpouse = spouseColumnAgi .-. roundE spouseDeduction .-. roundE spouseExemption
      combinedBalance = (preparedTaxpayer .+. preparedSpouse) `subtractNotBelowZero` threshold
      separateBalance = (preparedTaxpayer `subtractNotBelowZero` threshold) .+. (preparedSpouse `subtractNotBelowZero` threshold)
      preparedBalance = ifPos preparedTaxpayer (ifPos preparedSpouse separateBalance combinedBalance) combinedBalance
      preparedChoice = ifPos usePrepared preparedBalance minimumBalance
      chosenBalance = byStatusE (byStatus minimumBalance preparedChoice minimumBalance minimumBalance minimumBalance)
  taxedBalance <- interior "TaxedBalance" "taxed_balance" chosenBalance
  l17 <- keyOutput "L17" "ms_computed_tax" "Computed whole-dollar tax" (roundE (taxedBalance .*. rate msTaxRate2024))
  l18 <- keyOutput "L18" "ms_tax" "Computed tax before credits" l17

  l19 <- rawFact DollarsUnit "L19" "interest_penalty" "Interest and penalty"
  l20 <- rawFact DollarsUnit "L20" "credits" "Credits from Schedule C"
  l21 <- keyOutput "L21" "tax_after_credits" "Tax after credits" ((l18 .+. roundE l19) `subtractNotBelowZero` roundE l20)
  l22 <- rawFact DollarsUnit "L22" "total_payments" "Total payments"
  _ <- keyOutput "L23a" "refund" "Amount to be refunded" (roundE l22 `excessOf` l21)
  _ <- keyOutput "L25" "amount_due" "Amount due" (l21 `subtractNotBelowZero` roundE l22)

  outputs ["L13", "L16", "L17", "L18", "L21", "L23a", "L25"]
  declareMSObligations
