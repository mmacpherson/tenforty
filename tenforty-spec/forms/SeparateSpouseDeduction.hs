{-# LANGUAGE OverloadedStrings #-}

-- | The married-filing-separately rule that both spouses itemize or both
-- take the standard deduction, shared by the states whose forms state it
-- (tenforty-s48h.131).
--
-- The deduction line takes the larger of the prepared state itemized amount
-- and the standard deduction. On a separate return the spouse's state
-- election overrides that: if the spouse itemizes, this return must itemize
-- even below the standard deduction; if the spouse takes the standard
-- deduction, so must this return. The spouse's election is an optional fact;
-- absent, the larger is taken and the assumption is reported.
module SeparateSpouseDeduction
  ( separateSpouseDeduction,
    reportZeroItemized,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import TenForty

-- | The spouse election is valid only on a separate return. A required
-- state amount is checked before any record is emitted.
reportZeroItemized :: Text -> Text -> Text -> FormBuilder ()
reportZeroItemized state formLine election =
  reportedWhen
    (T.toLower state <> ".itemized_deductions.zero_assumed")
    ("state_facts." <> state <> ".itemized_deductions")
    (ReportInteger 0)
    (ReportAll [ReportStateTrue "spouse_claims_itemized_deductions", ReportNot (ReportStatePresent "itemized_deductions")])
    ( election
        <> " The standard deduction is unavailable, and the estimate uses zero for "
        <> formLine
        <> " because no state itemized amount was supplied. Pass state_facts."
        <> state
        <> "(spouse_claims_itemized_deductions=True, itemized_deductions=...) to give your amount."
    )

-- | @separateSpouseDeduction state stateName formLine rule source itemized standard@ declares
-- @state_facts.<state>.spouse_claims_itemized_deductions@ and returns the
-- deduction for every filing status. @rule@ quotes the form's rule with its
-- citation; it opens the fact's description and the reported assumption.
separateSpouseDeduction :: Text -> Text -> Text -> Text -> Text -> Expr Dollars -> Expr Dollars -> FormBuilder (Expr Dollars)
separateSpouseDeduction state stateName formLine rule source itemized standard = do
  reportZeroItemized state formLine ("Your spouse itemizes on a separate " <> stateName <> " return.")
  spouseItemizes <- stateFact BoolUnit "SpouseItemizes" "spouse_claims_itemized_deductions" description [(MarriedSeparate, ZeroIfAbsent)] False source
  reportedConventionUnlessSupplied
    (lower <> ".itemized_deductions.separate_spouse_consistent")
    "filing_status"
    "Married/Sep"
    ["spouse_claims_itemized_deductions"]
    assumption
  let larger = greaterOf itemized standard
      separate = ifTrue (present "SpouseItemizes") (ifTrue spouseItemizes itemized standard) larger
  pure (byStatusE (byStatus larger larger separate larger larger))
  where
    lower = T.toLower state
    description =
      "Married filing separately: True if your spouse claims itemized deductions on their "
        <> state
        <> " return, False if the spouse takes the "
        <> state
        <> " standard deduction. "
        <> rule
        <> " True makes this return itemize: the deduction is state_facts."
        <> state
        <> ".itemized_deductions (0 when absent), even below the standard deduction. False makes it take the standard deduction, even when the itemized amount is larger. Absent, the larger of the two is taken, assuming the spouse made the same choice, and the return reports "
        <> lower
        <> ".itemized_deductions.separate_spouse_consistent. This is the spouse's "
        <> state
        <> " election, not the federal one (standard_or_itemized)."
    assumption =
      rule
        <> " This return takes the larger of state_facts."
        <> state
        <> ".itemized_deductions and the standard deduction, assuming the spouse made the same choice. If the spouse itemizes, this return must itemize even below the standard deduction; if the spouse takes the standard deduction, so must this return. Pass state_facts."
        <> state
        <> "(spouse_claims_itemized_deductions=True) or =False to compute the spouse's actual election; either ends this record."
