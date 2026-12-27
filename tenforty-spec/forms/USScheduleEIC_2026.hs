module USScheduleEIC_2026 (eicColumns2026, wageEIC) where

import ScheduleEICCommon (EicColumn (..), tableEntry)
import TenForty

-- Rev. Proc. 2025-32 §4.06(1), p. 15 and 26 USC §32(b)(1).
-- Zero, one, two and three or more qualifying children, respectively.
-- These are table columns only. Eligibility is a separate worksheet decision.
eicColumns2026 :: (EicColumn, EicColumn, EicColumn, EicColumn)
eicColumns2026 =
  ( EicColumn 0.0765 0.0765 8680 664 (threshold 10860 18140) (threshold 19540 26820),
    EicColumn 0.34 0.1598 13020 4427 withChildren (threshold 51593 58863),
    EicColumn 0.40 0.2106 18290 7316 withChildren (threshold 58629 65899),
    EicColumn 0.45 0.2106 18290 8231 withChildren (threshold 62974 70244)
  )
  where
    withChildren = threshold 23890 31160
    threshold other joint = byStatus other joint other other other

-- Pub 596 ch. 4. Worksheet A looks up earned income and, when required, AGI.
-- tableEntry is checked against every interval in the published table,
-- including the maximum-credit rows and the eight shortened final rows.
wageEIC :: Expr Dollars -> Expr Dollars -> Expr Dollars
wageEIC amount children =
  let (none, one, two, three) = eicColumns2026
      at column = tableEntry column amount
   in ifGte children (dollars 3) (at three) $
        ifGte children (dollars 2) (at two) $
          ifPos children (at one) (at none)
