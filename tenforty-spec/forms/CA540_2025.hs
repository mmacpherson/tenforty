{-# LANGUAGE OverloadedStrings #-}

module CA540_2025
  ( ca540_2025,
  )
where

import CaliforniaIncome
import CaliforniaTax
import FormRefs
import TablesCA2025
import TenForty

ca540_2025 :: Either FormError Form
ca540_2025 = form "ca_540" 2025 $ do
  reportedConvention "ca.itemized_deductions.separate_spouse_consistent" "filing_status" "Married/Sep" "California Married/RDP filing separately: both spouses must itemize or both take the standard deduction (booklet line 18). This return takes the larger of the prepared California itemized deductions and the standard deduction, assuming the spouse's choice is consistent with it. If the spouse takes the standard deduction, pass state_facts.CA(itemized_deductions=0) so this return does too. If the spouse itemizes and this return's itemized deductions are below the standard deduction, this return must still itemize; tenforty does not compute that case and overstates the line 18 deduction by the difference."
  defineTable californiaBracketsTable2025

  -- Money lines are whole dollars (pre-printed .00 on Form 540).
  -- Line 13: Federal AGI (imported from US 1040)
  let federalAgi = importForm us1040L11
  l13 <- keyOutput "L13" "federal_agi" "Federal adjusted gross income" $ roundE federalAgi

  -- Schedule CA (540) Part I entries from the public inputs: line 1 (W-2 box
  -- 16 against box 1), line 2 (other states' bond interest) and the exempt
  -- part of federal Schedule 1 other income.
  (publicColumnB, publicColumnC) <- scheduleCaPublicEntries "https://www.ftb.ca.gov/forms/2025/2025-540-ca-instructions.html"
  -- The rest of Part I, as state facts that leave out the entries above.
  (otherColumnB, otherColumnC) <- scheduleCaOtherColumns "https://www.ftb.ca.gov/forms/2025/2025-540-ca-instructions.html"
  let columnB = roundE (importForm caScheduleCaTotalSub) .+. publicColumnB .+. otherColumnB
      columnC = roundE (importForm caScheduleCaTotalAdd) .+. publicColumnC .+. otherColumnC

  -- Line 14: Schedule CA line 27, column B. A negative column total moves to
  -- the other line as a positive amount (Schedule CA instructions, line 27).
  l14 <- interior "L14" "ca_subtractions" $ max0 columnB .+. max0 (neg columnC)

  -- Line 15: Federal AGI minus subtractions
  l15 <- interior "L15" "agi_minus_subtractions" $ l13 .-. l14

  -- Line 16: California adjustments - additions (Schedule CA line 27, column C)
  l16 <- interior "L16" "ca_additions" $ max0 columnC .+. max0 (neg columnB)

  -- Line 17: California AGI
  l17 <-
    keyOutput "L17" "ca_agi" "California adjusted gross income" $
      l15 .+. l16

  -- Line 18: the larger of California itemized deductions (Schedule CA (540)
  -- Part II line 30) and the standard deduction. California may be itemized
  -- whether or not the federal return itemizes (booklet line 18).
  itemized <- roundE <$> stateFact DollarsUnit "L18_itemized" "itemized_deductions" "Schedule CA (540) Part II line 29: the line 28 total, or the Itemized Deductions Worksheet result when federal AGI exceeds the form's threshold ('No. Transfer the amount on line 28 to line 29. Yes. Complete the Itemized Deductions Worksheet'). Before line 30's comparison with the standard deduction. Real and personal property taxes count; state income, SDI and sales taxes do not (line 5a), and the federal SALT cap does not apply." [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.ftb.ca.gov/forms/2025/2025-540-booklet.html"
  stdDed <-
    interior "StdDed" "ca_std_deduction" $
      byStatusE (fmap lit caStandardDeduction2025)
  l18 <- interior "L18" "deduction" $ greaterOf itemized stdDed

  -- Line 19: Taxable income (CA AGI minus deductions, not below zero)
  l19 <-
    keyOutput "L19" "ca_taxable_income" "California taxable income" $
      l17 `subtractNotBelowZero` l18

  -- Line 31: Tax Table at or below $100,000, Tax Rate Schedules above.
  l31 <-
    keyOutput "L31" "ca_bracket_tax" "Tax from the California Tax Table or Tax Rate Schedules" $
      californiaIncomeTax "ca_brackets_2025" californiaSchedule2025 l19

  -- Lines 7-10: exemption counts. Blindness is not modelled. The spouse
  -- senior box counts on a joint return; on a separate return line 9 does not
  -- say whether the filer claims it, so a checked box is refused.
  dependents <- factFor CountUnit "L10" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Line 10 dependents (total dependents on the federal return)"
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Line 9 senior exemption: filer 65 or older by December 31"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Line 9 senior exemption: spouse 65 or older by December 31 (joint return)"
  let personalCount = byStatusE (fmap lit (byStatus 1 2 1 1 2))
      spouseSenior = byStatusE (byStatus (dollars 0) (ifTrue spouse65 (dollars 1) (dollars 0)) (dollars 0) (dollars 0) (dollars 0))
  personalGroupCount <-
    interior "L7_9_count" "personal_senior_count" $
      sumOf [personalCount, ifTrue filer65 (dollars 1) (dollars 0), spouseSenior]

  -- Line 32: exemption credits after the AGI Limitation Worksheet.
  l32 <-
    interior "L32" "exemption_credits" $
      exemptionCredits
        caExemptionPhaseoutThreshold2025
        caExemptionPhaseoutInterval2025
        caPersonalExemption2025
        caDependentExemption2025
        l13
        personalGroupCount
        (asDollars dependents)

  -- Line 33: Tax after exemption credits
  l33 <-
    interior "L33" "tax_after_exemptions" $
      l31 `subtractNotBelowZero` l32

  -- Line 34: Other tax from Schedule G-1, FTB 5870A
  l34 <- roundE <$> rawFact DollarsUnit "L34" "other_tax_schedule_g" "Other tax from Schedule G-1"

  -- Line 35: Subtotal (L33 + L34)
  l35 <- interior "L35" "tax_subtotal" $ l33 .+. l34

  -- Line 46, the nonrefundable renter's credit: no input shows whether the
  -- filer rented a California principal residence, so none is claimed. It is
  -- reported where California AGI is within the Qualification Record's limit
  -- and there is tax for it to reduce.
  rentersCreditLimit <-
    interior "RentersCreditLimit" "renters_credit_agi_limit" $
      byStatusE (byStatus (dollars 53994) (dollars 107988) (dollars 53994) (dollars 107988) (dollars 107988))
  _ <-
    interior "ReportRentersCredit" "report_renters_credit" $
      ifPos l35 (ifGte rentersCreditLimit l17 (dollars 1) (dollars 0)) (dollars 0)
  reportedWhenLine "ca.form_540.line_46.renters_credit_not_claimed" "" "ReportRentersCredit" False "No nonrefundable renter's credit (Form 540 line 46) is claimed: no input shows whether the filer paid rent for at least half of 2025 on a California principal residence, and the other Qualification Record conditions. California AGI (line 17) is within its limit ($53,994 single or married/RDP filing separately, $107,988 otherwise), so a qualifying renter owes less: $60 single, $120 joint, head of household or qualifying surviving spouse/RDP, and $60 or $120 married/RDP filing separately by the Record's rule for spouses; line 48 is not less than 0. See the Nonrefundable Renter's Credit Qualification Record in the Form 540 booklet."

  -- Lines 40-47: Nonrefundable credits (simplified as single total)
  l47 <- roundE <$> rawFact DollarsUnit "L47" "total_credits" "Total nonrefundable credits"

  -- Line 48: Tax after credits
  l48 <-
    interior "L48" "tax_after_credits" $
      l35 `subtractNotBelowZero` l47

  -- Line 61: California alternative minimum tax (Schedule P (540) line 26),
  -- supplied because Schedule P is not computed (tenforty-s48h.86).
  l61 <- roundE <$> stateFact DollarsUnit "L61" "alternative_minimum_tax" "Form 540 line 61, California alternative minimum tax: Schedule P (540) line 26. California has its own AMT, which tenforty does not compute yet. Required with incentive stock option gains; itemizers with large property taxes or other Schedule P adjustments can also owe it without any, so supply it whenever Schedule P gives a tax." [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.ftb.ca.gov/forms/2025/2025-540-p.pdf"

  -- Line 62: Behavioral Health Services Tax (1% on taxable income > $1M),
  -- in whole dollars (line 62 worksheet).
  -- Note: Renamed from "Mental Health Services Tax" in 2024
  behavioralHealthTaxCalc <-
    interior "L62_calc" "behavioral_health_tax_calc" $
      (l19 .-. lit caBehavioralHealthThreshold2025) .*. rate caBehavioralHealthRate2025
  l62 <-
    keyOutput "L62" "behavioral_health_tax" "Behavioral Health Services Tax" $
      roundE (max0 behavioralHealthTaxCalc)

  -- Line 63: Other taxes and credit recapture
  l63 <- roundE <$> rawFact DollarsUnit "L63" "other_taxes" "Other taxes and credit recapture"

  -- Line 64: Total tax
  l64 <-
    keyOutput "L64" "ca_total_tax" "California total tax" $
      l48 .+. l61 .+. l62 .+. l63

  -- Payments section (lines 71-74, 91-111)
  l71 <- roundE <$> rawFact DollarsUnit "L71" "ca_withholding" "California income tax withheld"
  l72 <- roundE <$> rawFact DollarsUnit "L72" "estimated_payments" "Estimated tax payments"
  l73 <- roundE <$> rawFact DollarsUnit "L73" "extension_payment" "Amount paid with extension"
  l74 <- roundE <$> rawFact DollarsUnit "L74" "excess_sdi" "Excess SDI or VPDI withheld"

  l75 <-
    interior "L75" "total_payments_before_credits" $
      sumOf [l71, l72, l73, l74]

  -- Refundable credits
  -- Line 91: CA EITC (from FTB 3514)
  l91 <- interior "L91" "ca_eitc" $ importForm caFtb3514L18
  l92 <- roundE <$> rawFact DollarsUnit "L92" "young_child_credit" "Young Child Tax Credit"
  l93 <- roundE <$> rawFact DollarsUnit "L93" "foster_youth_credit" "Foster Youth Tax Credit"
  l94 <- roundE <$> rawFact DollarsUnit "L94" "other_refundable_credits" "Other refundable credits"

  l95 <-
    interior "L95" "total_refundable_credits" $
      sumOf [l91, l92, l93, l94]

  l96 <-
    keyOutput "L96" "total_payments" "Total payments and refundable credits" $
      l75 .+. l95

  -- Refund or amount owed
  _l110 <-
    keyOutput "L110" "overpayment" "Amount overpaid" $
      l96 `excessOf` l64

  _l111 <-
    keyOutput "L111" "amount_owed" "Amount you owe" $
      l64 `subtractNotBelowZero` l96

  -- The rate-schedule bracket that holds l19, as tax per dollar: the
  -- same table as the tax, with a threshold amount in the lower bracket.
  _ <-
    keyOutput "L19BracketRate" "ca_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. bracketRateAt californiaBracketsTable2025 l19

  requireThat (Require "ca_separate_spouse_senior" [MarriedSeparate] [] ["Spouse65"] [Equal (IntegerLiteral 0) (IntegerLiteral 1)] "CA Married/RDP filing separately: Form 540 line 9 does not settle whether a separate return claims the spouse's senior exemption credit, so spouse_65_or_older=True is refused.")
  rejects "ca_state_adjustment" ["state-adjustment"] "Graph California does not read the deprecated state_adjustment (tenforty-yu51). OTS reads it as a Schedule CA (540) Part II addition to California itemized deductions; on graph, pass the whole California itemized amount as state_facts.CA(itemized_deductions=...) (Schedule CA Part II line 29), and Schedule CA Part I income adjustments as state_facts.CA(income_subtractions=..., income_additions=...), leaving out what tenforty enters itself from taxable_exempt_interest, taxable_other_income and state_wages."
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (NonnegativePublicAmount "alternative_minimum_tax")
  declare (RequiredWhen "alternative_minimum_tax" "ca.alternative_minimum_tax.incentive_stock_options" ["incentive-stock-option-gain"] False "California has its own alternative minimum tax, which tenforty does not compute yet (Schedule P (540)). Incentive stock option gains need Form 540 line 61 from Schedule P (540) line 26.")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Nonzero federal itemized expenses require California's own itemized deductions: pass state_facts.CA(itemized_deductions=...) with Schedule CA (540) Part II line 29. The federal inputs cannot identify it: state_and_local_taxes mixes state income tax, which California disallows, with property tax, which it allows without the federal cap. California chooses its deduction independently of the federal return, so the amount is needed under the federal Standard election too.")
  publicOutput "state_adjusted_gross_income" "L17"
  publicOutput "state_taxable_income" "L19"
  publicOutput "state_tax_bracket" "L19BracketRate"
  publicOutput "state_total_tax" "L64"

  outputs
    [ "L19BracketRate",
      "L13",
      "L17",
      "L19",
      "L31",
      "L35",
      "L48",
      "L62",
      "L64",
      "L75",
      "L95",
      "L96",
      "L110",
      "L111"
    ]
