{-# LANGUAGE OverloadedStrings #-}

-- | Form IT-201 lines 20 and 21, the New York additions read from public
-- facts (IT-201-I 2024 and 2025, p. 7 line 20 and p. 8 line 21).
--
-- * Line 20 adds interest on bonds and obligations of states other than New
--   York and their local governments that federal AGI leaves out. Federal
--   Form 1040 line 2a does not say which obligations paid it, so a nonzero
--   amount there requires the New York-taxable part as a state fact.
--
-- * Line 21 adds the 414(h) retirement contributions shown on a New York
--   public employee's Form W-2. Nothing in the federal return shows them, so
--   they are an optional fact; without it the line is 0 and the library
--   reports that assumption when there are wages.
module NewYorkAdditions
  ( newYorkAdditionsFromFacts,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that New York taxes: interest on bonds and obligations of states other than New York and of their local governments, including such interest and dividends from tax-exempt bond mutual funds and money market funds. Interest on New York State and New York local obligations stays exempt. IT-201 line 20 adds this part (IT-201-I p. 7). Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it; 0 when all of it is from New York obligations. At most tax_exempt_interest."

publicEmployee414hDescription :: Text
publicEmployee414hDescription =
  "The section 414(h) retirement contributions shown on Form W-2 of a public employee of New York State or its local governments (the State and Local, Teachers', New York City and other public retirement systems the instructions list). Federal wages leave them out, and IT-201 line 21 adds them back (IT-201-I p. 8). Optional: without it line 21 is 0, and a return with wages reports that assumption. Nonnegative."

-- | Lines 20 and 21, whole dollars. The argument is the year's IT-201-I URL.
newYorkAdditionsFromFacts :: Text -> FormBuilder (Expr Dollars, Expr Dollars)
newYorkAdditionsFromFacts source = do
  exemptInterest <-
    interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" $
      roundE (importForm us1040L2a)
  taxableExempt <- stateFact DollarsUnit "TaxableExemptInterest" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False source
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part New York taxes (other states' obligations), which the federal amount does not identify.")
  taxableExemptRounded <-
    interior "TaxableExemptInterestRounded" "taxable_exempt_interest_rounded" $
      roundE taxableExempt
  requireThat (Require "ny_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableExemptInterestRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.NY.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  l20 <-
    interior "L20" "ny_addition_interest" $
      smallerOf taxableExemptRounded exemptInterest
  contributions <- stateFact DollarsUnit "L21_414h" "public_employee_414h_contributions" publicEmployee414hDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False source
  declare (NonnegativePublicAmount "public_employee_414h_contributions")
  l21 <-
    interior "L21" "ny_addition_pub_employee" $
      roundE contributions
  pure (l20, l21)
