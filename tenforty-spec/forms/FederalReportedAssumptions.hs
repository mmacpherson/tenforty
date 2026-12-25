{-# LANGUAGE OverloadedStrings #-}

-- | Federal assumptions reported from the request alone, and the federal
-- bound on the request's dependent counts.
module FederalReportedAssumptions
  ( medicareWagesAssumption,
    childTaxCreditAssumptions,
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
