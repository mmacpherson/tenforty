-- | Form 540 line 31 and the line 32 AGI Limitation Worksheet.
--
-- Line 31 (2024 and 2025 booklets, line 31; header of the Tax Rate
-- Schedules): taxable income of \$100,000 or less is priced from the
-- California Tax Table, and above it from the Tax Rate Schedules.
--
-- * Table rows are whole-dollar ranges "at least k*100 - 49, but not over
--   k*100 + 50", each priced at its midpoint k*100 on the printed schedule,
--   rounded to the dollar. The opening row (1 to 50) is the schedule at 0, and
--   the closing row (99,951 to 100,000) is half width, priced at 99,975.
--   Rows were checked against both years' tables in
--   tests/ca_540_tax_table_test.py.
--
-- * The schedules print bases rounded to cents, so they are not the bracket
--   integral of the marginal rates. Step 4 rounds the rate product to cents,
--   adds the base and rounds the sum to the dollar. Amounts are held in cents
--   so that each quotient is one correctly rounded division of whole numbers
--   and an exact half rounds up.
--
-- Line 19 is a whole-dollar entry, so the table reads it without fractions.
module CaliforniaTax
  ( ScheduleRow (..),
    californiaIncomeTax,
    exemptionCredits,
  )
where

import TenForty
import TenForty.TaxTable (mkTaxTable, taxTableBandIncome)

-- | One printed schedule row: over @over@, the base tax plus the rate (in
-- tenths of a percent) of the amount over @over@.
data ScheduleRow = ScheduleRow
  { rowOver :: ByStatus (Amount Dollars),
    rowBase :: ByStatus (Amount Dollars),
    rowRateTenthsOfPercent :: Integer
  }

printedScheduleTax :: [ScheduleRow] -> Expr Dollars -> Expr Dollars
printedScheduleTax [] _ = error "printedScheduleTax: empty schedule"
printedScheduleTax (first : rest) income =
  foldl (\below row -> ifPos (income .-. over row) (rowTax row) below) (rowTax first) rest
  where
    over row = byStatusE (fmap lit (rowOver row))
    rowTax row =
      roundE (quotient (baseCents row .+. productCents row) (dollars 100))
    baseCents row = byStatusE (fmap (\(Amount base) -> dollars (base * 100)) (rowBase row))
    productCents row =
      roundE
        ( quotient
            ((income .-. over row) .*. rate (fromIntegral (rowRateTenthsOfPercent row)))
            (dollars 10)
        )
    quotient numerator denominator = dollars 1 .*. (numerator ./. denominator)

-- | The row midpoint for whole-dollar taxable income. Adding \$49 puts row
-- k*100 - 49 .. k*100 + 50 on the \$100 grid anchored at zero, whose start is
-- the printed row's midpoint.
tableMidpoint :: TableId -> Expr Dollars -> Expr Dollars
tableMidpoint rateSchedule taxableIncome =
  ifPos
    (taxableIncome .-. dollars 99950)
    (dollars 99975)
    (taxTableBandIncome rows (taxableIncome .+. dollars 49))
  where
    rows = case mkTaxTable 100 (Amount 0) rateSchedule of
      Right table -> table
      Left err -> error ("tableMidpoint: " ++ err)

-- | Line 31 for whole-dollar taxable income.
californiaIncomeTax :: TableId -> [ScheduleRow] -> Expr Dollars -> Expr Dollars
californiaIncomeTax rateSchedule schedule taxableIncome =
  ifPos
    (taxableIncome .-. dollars 100000)
    (printedScheduleTax schedule taxableIncome)
    (printedScheduleTax schedule (tableMidpoint rateSchedule taxableIncome))

-- | AGI Limitation Worksheet lines a-n (booklet line 32): each exemption
-- credit loses \$6 per started @interval@ of federal AGI over @threshold@. The
-- personal, blind and senior group (lines f-i) and the dependent group (lines
-- j-m) are each floored at zero before they are added (line n).
exemptionCredits ::
  ByStatus (Amount Dollars) ->
  ByStatus (Amount Dollars) ->
  Amount Dollars ->
  Amount Dollars ->
  Expr Dollars ->
  Expr Dollars ->
  Expr Dollars ->
  Expr Dollars
exemptionCredits threshold interval personalCredit dependentCredit federalAgi personalCount dependentCount =
  max0 ((lit personalCredit .-. reduction) .*. (personalCount ./. dollars 1))
    .+. max0 ((lit dependentCredit .-. reduction) .*. (dependentCount ./. dollars 1))
  where
    excess = max0 (federalAgi .-. byStatusE (fmap lit threshold))
    startedIntervals = neg (floorE (neg (dollars 1 .*. (excess ./. byStatusE (fmap lit interval)))))
    reduction = startedIntervals .*. rate 6
