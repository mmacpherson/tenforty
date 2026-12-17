-- | Form IT-201 line 39, New York State tax (IT-201-I 2024 and 2025, "How to
-- calculate your New York State tax", the New York State tax rate schedule
-- and Tax computation worksheets 1-16).
--
-- * New York AGI (line 33) of \$107,650 or less: the New York State Tax Table
--   when taxable income (line 38) is under \$65,000, otherwise the rate
--   schedule. Table rows are \$50 wide, priced at their midpoint on the
--   printed schedule and rounded half up, except that the published table
--   starts the joint 5.25% bracket from \$976.25, the bracket integral, where
--   the schedule prints \$976; the opening rows 0-13, 13-25 and 25-50 are
--   printed amounts. Rows were checked against both years' tables in
--   tests/ny_it201_tax_table_test.py.
--
-- * New York AGI over \$107,650: the tax computation worksheets. The lowest
--   band phases in the flat top-bracket rate over \$50,000 of AGI above
--   \$107,650 (worksheets 1, 7, 12); each higher band adds its recapture base
--   and phases in its incremental benefit over \$50,000 of AGI above the band's
--   start (worksheets 2-5, 8-10, 13-15). AGI over \$25,000,000 pays the top rate
--   on all taxable income (worksheets 6, 11, 16).
--
-- * The printed schedule carries whole-dollar bases, so it is not the bracket
--   integral of the rates. Amounts are held in ten-thousandths of a dollar, so
--   every product is an exact whole number and each quotient is one correctly
--   rounded division; the worksheet fraction is rounded to four places and
--   line 39 to the dollar, half up (IT-201-I p. 2). Worksheet lines between
--   them are not rounded.
module NewYorkTax
  ( RecaptureBand (..),
    NewYorkSchedule (..),
    newYorkIncomeTax,
    newYorkSchedules,
  )
where

import StateTaxTable
import TenForty

-- | A printed schedule row: over @over@, the base plus @rateBasisPoints@ of
-- the excess.
data ScheduleRow = ScheduleRow
  { rowOver :: Rational,
    rowBase :: Rational,
    rowRateBasisPoints :: Rational
  }

-- | A tax computation worksheet band above the lowest one.
data RecaptureBand = RecaptureBand
  { bandStart :: Rational,
    recaptureBase :: Rational,
    incrementalBenefit :: Rational
  }

-- | One filing status's printed schedule and worksheets.
data NewYorkSchedule = NewYorkSchedule
  { scheduleRows :: [(Rational, Rational, Rational)],
    flatRateBasisPoints :: Rational,
    recaptureBands :: [RecaptureBand]
  }

unitsPerDollar :: Rational
unitsPerDollar = 10000

agiThreshold, flatPhaseInEnd, phaseInWidth, topRateAgi, tableCeiling :: Rational
agiThreshold = 107650
flatPhaseInEnd = 157650
phaseInWidth = 50000
topRateAgi = 25000000
tableCeiling = 65000

quotient :: Expr Dollars -> Expr Dollars -> Expr Dollars
quotient numerator denominator = dollars 1 .*. (numerator ./. denominator)

times :: Expr Dollars -> Rational -> Expr Dollars
times amount factor = amount .*. rate factor

scheduleUnits :: NewYorkSchedule -> Expr Dollars -> Expr Dollars
scheduleUnits schedule income =
  case map toRow (scheduleRows schedule) of
    [] -> error "scheduleUnits: empty schedule"
    first : rest ->
      foldl (\below row -> ifPos (income .-. dollars (rowOver row)) (rowUnits row) below) (rowUnits first) rest
  where
    toRow (over, base, basisPoints) = ScheduleRow over base basisPoints
    rowUnits row =
      dollars (rowBase row * unitsPerDollar)
        .+. ((income .-. dollars (rowOver row)) `times` rowRateBasisPoints row)

-- | Worksheet line 7 or 8: the share of \$50,000 by which AGI exceeds @start@,
-- capped at one and rounded to four places, in basis points.
phaseInBasisPoints :: Expr Dollars -> Rational -> Expr Dollars
phaseInBasisPoints agi start =
  roundE (quotient (minE (max0 (agi .-. dollars start)) (dollars phaseInWidth) `times` unitsPerDollar) (dollars phaseInWidth))

wholeDollars :: Expr Dollars -> Expr Dollars
wholeDollars units = roundE (quotient units (dollars unitsPerDollar))

worksheetTax :: NewYorkSchedule -> Expr Dollars -> Expr Dollars -> Expr Dollars
worksheetTax schedule agi income =
  foldl band lowestBand (recaptureBands schedule)
  where
    scheduled = scheduleUnits schedule income
    flat = income `times` flatRateBasisPoints schedule
    phaseIn = phaseInBasisPoints agi agiThreshold
    lowestBand =
      ifGte
        agi
        (dollars flatPhaseInEnd)
        (wholeDollars flat)
        ( roundE
            ( quotient
                ((scheduled `times` unitsPerDollar) .+. ((flat .-. scheduled) .*. (phaseIn ./. dollars 1)))
                (dollars (unitsPerDollar * unitsPerDollar))
            )
        )
    band below (RecaptureBand start base benefit) =
      ifPos
        (income .-. dollars start)
        ( wholeDollars
            ( scheduled
                .+. dollars (base * unitsPerDollar)
                .+. (phaseInBasisPoints agi start `times` benefit)
            )
        )
        below

-- | Line 39 from New York AGI (line 33) and taxable income (line 38), both
-- whole dollars.
newYorkIncomeTax :: TableId -> ByStatus NewYorkSchedule -> Expr Dollars -> Expr Dollars -> Expr Dollars
newYorkIncomeTax rateSchedule schedules agi income =
  ifPos
    (agi .-. dollars topRateAgi)
    (wholeDollars (income `times` 1090))
    ( ifPos
        (agi .-. dollars agiThreshold)
        (byStatusE (fmap (\schedule -> worksheetTax schedule agi income) schedules))
        tableOrSchedule
    )
  where
    scheduleDollars amount =
      byStatusE (fmap (\schedule -> quotient (scheduleUnits schedule amount) (dollars unitsPerDollar)) schedules)
    tableOrSchedule =
      stateTaxTableBy
        [FixedRow 13 0, FixedRow 25 1, FixedRow 50 2, GridRows tableCeiling 50 25]
        rateSchedule
        tableScheduleDollars
        (roundE (scheduleDollars income))
        income
    tableScheduleDollars amount =
      byStatusE (fmap (\schedule -> quotient (scheduleUnits schedule amount) (dollars unitsPerDollar)) (tableSchedules schedules))

-- | The printed New York State tax rate schedules and worksheet amounts, the
-- same in the 2024 and 2025 IT-201-I (pp. 33-39): single and married filing
-- separately; married filing jointly and qualifying surviving spouse; head of
-- household. Rates are in basis points.
newYorkSchedules :: ByStatus NewYorkSchedule
newYorkSchedules = byStatus single joint single headOfHousehold joint
  where
    single =
      NewYorkSchedule
        [ (0, 0, 400),
          (8500, 340, 450),
          (11700, 484, 525),
          (13900, 600, 550),
          (80650, 4271, 600),
          (215400, 12356, 685),
          (1077550, 71413, 965),
          (5000000, 449929, 1030),
          (25000000, 2509929, 1090)
        ]
        600
        [ RecaptureBand 215400 568 1831,
          RecaptureBand 1077550 2399 30172,
          RecaptureBand 5000000 32571 32500
        ]
    joint =
      NewYorkSchedule
        [ (0, 0, 400),
          (17150, 686, 450),
          (23600, 976, 525),
          (27900, 1202, 550),
          (161550, 8553, 600),
          (323200, 18252, 685),
          (2155350, 143754, 965),
          (5000000, 418263, 1030),
          (25000000, 2478263, 1090)
        ]
        550
        [ RecaptureBand 161550 333 807,
          RecaptureBand 323200 1140 2747,
          RecaptureBand 2155350 3887 60350,
          RecaptureBand 5000000 64237 32500
        ]
    headOfHousehold =
      NewYorkSchedule
        [ (0, 0, 400),
          (12800, 512, 450),
          (17650, 730, 525),
          (20900, 901, 550),
          (107650, 5672, 600),
          (269300, 15371, 685),
          (1616450, 107651, 965),
          (5000000, 434163, 1030),
          (25000000, 2494163, 1090)
        ]
        600
        [ RecaptureBand 269300 787 2289,
          RecaptureBand 1616450 3076 45261,
          RecaptureBand 5000000 48337 32500
        ]

-- | The schedules the published tax table is priced on: the printed ones, with
-- the joint 5.25% bracket based at \$976.25 (22 joint rows from \$23,600 differ
-- by \$1 from the printed \$976; tests/ny_it201_tax_table_test.py).
tableSchedules :: ByStatus NewYorkSchedule -> ByStatus NewYorkSchedule
tableSchedules schedules =
  schedules
    { bsMarriedJoint = jointTable (bsMarriedJoint schedules),
      bsQualifyingWidow = jointTable (bsQualifyingWidow schedules)
    }
  where
    jointTable schedule = schedule {scheduleRows = map jointRow (scheduleRows schedule)}
    jointRow (23600, 976, rate') = (23600, 976.25, rate')
    jointRow row = row
