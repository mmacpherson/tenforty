{-# LANGUAGE OverloadedStrings #-}

-- | Assumptions New York, Michigan and Pennsylvania report from the request
-- alone, with the records Python has always written for the graph engine.
module ReportedAssumptions
  ( newYorkReportedAssumptions,
    michiganReportedAssumptions,
    pennsylvaniaReportedAssumptions,
  )
where

import TenForty

newYorkReportedAssumptions :: FormBuilder ()
newYorkReportedAssumptions = do
  reportedWhen
    "ny.it201.city_resident_tax_not_included"
    ""
    (ReportText "not_included")
    ReportAlways
    "New York state_total_tax is New York State tax only (Form IT-201 line 46). New York City and Yonkers resident income taxes (lines 47-58) are not computed or included: the return is figured as if the filer lived outside both cities. A full-year New York City resident owes city tax of about 3.1% to 3.9% of New York taxable income on top of it (rates 3.078% to 3.876%); a Yonkers resident owes a surcharge on the State tax (16.75% of it for 2024 and 2025)."
  reportedWhen
    "ny.it201.line_21.no_414h_contributions"
    "state_facts.NY.public_employee_414h_contributions"
    (ReportInteger 0)
    (ReportAll [ReportNonzero "wages", ReportNot (ReportStatePresent "public_employee_414h_contributions")])
    "New York Form IT-201 line 21 is 0: no public-employee 414(h) retirement contributions are added back. A public employee of New York State or its local governments adds the 414(h) contributions shown on Form W-2, which federal wages leave out (IT-201-I line 21); each $1,000 of them adds about $40 to $109 of State tax, by bracket. Pass state_facts.NY(public_employee_414h_contributions=...) with the W-2 amount, or 0 to state that there are none."

michiganReportedAssumptions :: FormBuilder ()
michiganReportedAssumptions = do
  reportedWhen
    "mi.city_income_tax_not_included"
    ""
    (ReportText "not_included")
    ReportAlways
    "Michigan state_total_tax is the state income tax only (MI-1040 line 21, plus use tax). Michigan city income taxes, levied by Detroit and about two dozen other cities on their residents and on nonresidents who work there, are filed on a separate city return and are not computed or included: the return is figured as if the filer owed no city income tax. A Detroit resident owes 2.4% of city taxable income on top of it (1.2% for a nonresident who works in Detroit); the other cities' resident rates are 1% to 2%."
  reportedWhen
    "mi.schedule_1.line_10.us_obligation_interest_taxed"
    "state_facts.MI.subtractions"
    (ReportText "taxed")
    ( ReportAll
        [ ReportAny [ReportNonzero "taxable-interest", ReportNonzero "ordinary-dividends"],
          ReportNot (ReportStatePresent "subtractions")
        ]
    )
    "Michigan Schedule 1 line 10 subtracts income from U.S. government obligations (Series EE bonds, Treasury bills, notes and bonds, and fund dividends from them) included in federal AGI. No input separates it from taxable_interest or ordinary_dividends, so none was subtracted: Michigan tax is too high by 4.25% of any such income (tenforty-s48h.91). Include it in state_facts.MI(subtractions=...), the rest of Schedule 1 line 31; supplying that fact, 0 included, settles Schedule 1 and ends this record."

pennsylvaniaReportedAssumptions :: FormBuilder ()
pennsylvaniaReportedAssumptions =
  reportedWhen
    "pa.pa_40.line_1a.federal_wages"
    "state_facts.PA.state_wages"
    (ReportText "w2_box_1")
    (ReportAll [ReportNonzero "wages", ReportNot (ReportStatePresent "state_wages")])
    "PA-40 line 1a compensation is taken as w2_income, federal W-2 box 1. Pennsylvania also taxes employee elective deferrals to 401(k), 403(b) and similar plans, which box 1 leaves out; W-2 box 16 usually shows PA compensation (PA-40 IN, Line 1a). With such deferrals, PA tax is understated. Pass state_facts.PA(state_wages=...) with W-2 box 16."
