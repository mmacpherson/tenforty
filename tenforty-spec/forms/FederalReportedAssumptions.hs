{-# LANGUAGE OverloadedStrings #-}

-- | Federal assumptions reported from the request alone, and the federal
-- bound on the request's dependent counts.
module FederalReportedAssumptions
  ( medicareWagesAssumption,
    childTaxCreditAssumptions,
    specialRateGainAssumption,
    retirementDistributionsAssumption,
  )
where

import TenForty

medicareWagesAssumption :: FormBuilder ()
medicareWagesAssumption =
  reportedWhen
    "federal.form_8959.line_1.w2_box_1_used_as_box_5"
    ""
    (ReportText "w2_box_1")
    (ReportPositive "wages")
    "For Additional Medicare Tax (Form 8959), tenforty assumes W-2 box 5 equals box 1. If they differ, this estimate may be off. Keep w2_income at box 1."

retirementDistributionsAssumption :: FormBuilder ()
retirementDistributionsAssumption =
  reportedWhen
    "federal.retirement_distributions.no_additional_tax"
    ""
    (ReportText "qualified")
    (ReportAny [ReportPositive "taxable-ira-distributions", ReportPositive "taxable-pensions"])
    "taxable_ira_distributions and taxable_pensions are taken as ordinary income only: tenforty adds no additional tax on them. Additional tax can be due: the 10% tax on a distribution before age 59 1/2 unless an exception applies (Form 5329, Schedule 2 line 8), and the excise tax on a required minimum distribution not taken unless it is waived, which applies to the amount not distributed rather than to a distribution. If either applies, the federal tax is understated."

childTaxCreditAssumptions :: FormBuilder ()
childTaxCreditAssumptions = do
  reportedWhen
    "federal.schedule_8812.line_4.all_dependents_qualifying_children"
    "num_ctc_dependents"
    (ReportText "all_dependents")
    (ReportAll [ReportPositive "dependent-count", ReportNot (ReportPresent "ctc-dependent-count")])
    "num_ctc_dependents was not supplied, so all num_dependents are treated as qualifying children for the federal child tax credit (Schedule 8812 line 4) and state child deductions or credits that follow it, rather than other dependents (line 6). Pass num_ctc_dependents explicitly (including 0 if none are qualifying children under 17)."
  requireInputs
    InputRequire
      { inputRequireId = "ctc-dependent-count-bound",
        inputRequireStatuses = allFilingStatuses,
        inputRequirePresent = ["ctc-dependent-count"],
        inputRequirePredicates = [InputLessEqual "ctc-dependent-count" "dependent-count"],
        inputRequireMessage = "num_ctc_dependents cannot exceed num_dependents."
      }

specialRateGainAssumption :: FormBuilder ()
specialRateGainAssumption =
  reportedWhen
    "federal.schedule_d.lines_18_19.final_amounts_as_supplied"
    ""
    (ReportText "as_supplied")
    (ReportAny [ReportPositive "collectibles-gain", ReportPositive "unrecaptured-section-1250-gain"])
    "collectibles_gain and unrecaptured_section_1250_gain are used as the final Schedule D line 18 and 19 amounts. tenforty does not work the 28% Rate Gain Worksheet or the Unrecaptured Section 1250 Gain Worksheet, so it does not allocate a loss or carryover to these gains or adjust for a source those worksheets treat separately (such as the section 1202 exclusion). If any applies, enter the amounts those worksheets give; a negative short_term_capital_gains is still refused beside either amount, whatever the worksheets give."
