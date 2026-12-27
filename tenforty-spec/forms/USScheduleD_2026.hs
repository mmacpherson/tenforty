-- | Schedule D (2026) page 2 and Form 1040 line 7a.
-- https://www.irs.gov/pub/irs-pdf/f1040sd.pdf
-- Both special amounts are supplied after their component worksheets.
module USScheduleD_2026 (scheduleD, gainInputs, regularTax, partIII, recoverCent) where

import Data.Text (Text)
import FederalTaxTable (form1040TaxOnAmount)
import TenForty

gainInputs :: [Text]
gainInputs = ["us_schedule_d_L7", "us_schedule_d_L15", "us_schedule_d_L18", "us_schedule_d_L19"]

scheduleD :: Either FormError Form
scheduleD = form "us_schedule_d" 2026 $ do
  short <- keyInput "L7" "short" "Net short-term gain or loss"
  long <- keyInput "L15" "long" "Net long-term gain or loss"
  -- Opposite signs can put a one-cent gain or loss at a Tax Table edge.
  let cents x = roundE (x .*. rate 100)
  net <- interior "L16" "net" (dollars 1 .*. ((cents short .+. cents long) ./. dollars 100))
  let yes x = ifPos x (dollars 1) (dollars 0)
  eligible <- interior "L17" "both_gains" (yes (smallerOf net long))
  collectibles <- keyInput "L18" "collectibles" "28% rate gain included in line 15"
  unrecaptured <- keyInput "L19" "unrecaptured" "Unrecaptured section 1250 gain included in line 15"
  plain <- interior "L20" "no_special" (ifPos (collectibles .+. unrecaptured) (dollars 0) eligible)
  let floorLoss = byStatusE (fmap dollars (byStatus (-3000) (-3000) (-1500) (-3000) (-3000)))
  loss <- interior "L21" "loss" (greaterOf floorLoss (smallerOf net (dollars 0)))
  qualified <- keyInput "Qualified" "qualified" "Form 1040 line 3a"
  dividends <- interior "L22" "has_qualified" (ifPos eligible (dollars 0) (yes qualified))
  _ <- interior "Allowed" "allowed" (ifPos net net loss)
  _ <- interior "Preferential" "preferential" (greaterOf eligible dividends)
  _ <- interior "Special" "special" (eligible .-. plain)
  outputs ["L15", "L16", "L18", "L19", "Allowed", "Preferential", "Special"]

-- Rev. Proc. 2025-32 sections 4.01, 4.03 and Form 6251 lines 19 and 25.
zeroTop, fifteenTop :: Expr Dollars
zeroTop = byStatusE (fmap dollars (byStatus 49450 98900 49450 66200 98900))
fifteenTop = byStatusE (fmap dollars (byStatus 545500 613700 306850 579600 613700))

-- Schedule D and qualified dividends use the same regular-tax basis for
-- AMT. No Form 4952 election, prior loss or special basis adjustment.
fromD :: LineId -> Expr Dollars
fromD lid = importForm (lineRef "us_schedule_d" lid)

-- Report amounts at whole-cent boundaries without letting cancellation
-- send a worksheet's ordinary base to the preceding Tax Table row.
ordinaryBase :: Expr Dollars -> Expr Dollars -> Expr Dollars
ordinaryBase total preferred = recoverCent (total `subtractNotBelowZero` preferred)

recoverCent :: Expr Dollars -> Expr Dollars
recoverCent raw =
  -- Cancellation error follows total income, even for a small base.
  -- At $5 million one binary64 ulp is about $9.3e-10. A $1e-8 window
  -- absorbs several ulps while moving continuous tax by at most
  -- \$3.7e-9 at 37%. A genuine sub-cent base just below a Tax Table
  -- boundary within this window can still land in the higher row.
  let cent = dollars 1 .*. (roundE (raw .*. rate 100) ./. dollars 100)
      distance = greaterOf (raw .-. cent) (cent .-. raw)
   in ifGte (dollars 1e-8) distance cent raw

-- https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf line 16
-- https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf Schedule D Tax Worksheet
regularTax :: Expr Dollars -> FormBuilder (Expr Dollars)
regularTax taxable = do
  let tax = form1040TaxOnAmount "federal_brackets_2026"
      cell k = interior k ""
      special = fromD "Special"
  ordinary <- cell "Ordinary" (tax taxable)
  q2 <- cell "Q2" (importForm (lineRef "wages" "L3a"))
  q3 <- cell "Q3" (max0 (smallerOf (fromD "L15") (fromD "L16")))
  q4 <- cell "Q4" (q2 .+. q3)
  q5 <- cell "Q5" (ordinaryBase taxable q4)
  q6 <- cell "Q6" zeroTop
  q7 <- cell "Q7" (smallerOf taxable q6)
  q8 <- cell "Q8" (smallerOf q5 q7)
  q9 <- cell "Q9" (q7 .-. q8)
  q10 <- cell "Q10" (smallerOf taxable q4)
  q12 <- cell "Q12" (q10 `subtractNotBelowZero` q9)
  q13 <- cell "Q13" fifteenTop
  q14 <- cell "Q14" (smallerOf taxable q13)
  q15 <- cell "Q15" (q5 .+. q9)
  q16 <- cell "Q16" (q14 `subtractNotBelowZero` q15)
  q17 <- cell "Q17" (smallerOf q12 q16)
  q18 <- cell "Q18" (q17 .*. rate 0.15)
  q19 <- cell "Q19" (q9 .+. q17)
  q20 <- cell "Q20" (q10 `subtractNotBelowZero` q19)
  q21 <- cell "Q21" (q20 .*. rate 0.20)
  q22 <- cell "Q22" (tax q5)
  q23 <- cell "Q23" (sumOf [q18, q21, q22])
  q25 <- cell "Q25" (smallerOf q23 ordinary)

  -- Under these exclusions D6 = Q2, D7 = D9 = Q3 and D10 = Q4.
  let top24 = byStatusE (fmap dollars (byStatus 201775 403550 201775 201750 403550))
      zero = dollars 0
      whenPositive x y = ifPos x y zero
  d11 <- cell "D11" (fromD "L18" .+. fromD "L19")
  d12 <- cell "D12" (smallerOf q3 d11)
  d13 <- cell "D13" (q4 `subtractNotBelowZero` d12)
  d14 <- cell "D14" (ordinaryBase taxable d13)
  d17 <- cell "D17" (smallerOf d14 q7)
  d19 <- cell "D19" (smallerOf taxable top24)
  d20 <- cell "D20" (smallerOf d14 d19)
  d21 <- cell "D21" (greaterOf q5 d20)
  d22 <- cell "D22" (q7 .-. d17)
  let pastZero = taxable .-. q7
  d23 <- cell "D23" (whenPositive pastZero (smallerOf taxable d13))
  d24 <- cell "D24" (whenPositive pastZero d22)
  d25 <- cell "D25" (d23 `subtractNotBelowZero` d24)
  -- Line 28 includes ordinary bracket room used by special gains.
  -- The remaining 25% and 28% amounts do not consume the 15% band.
  d28 <- cell "D28" (d21 .+. d22)
  d29 <- cell "D29" (q14 `subtractNotBelowZero` d28)
  d30 <- cell "D30" (smallerOf d25 d29)
  d31 <- cell "D31" (d30 .*. rate 0.15)
  d32 <- cell "D32" (d24 .+. d30)
  d33 <- cell "D33" (d23 `subtractNotBelowZero` d32)
  d34 <- cell "D34" (d33 .*. rate 0.20)
  d35 <- cell "D35" (smallerOf q3 (fromD "L19"))
  d36 <- cell "D36" (q4 .+. d21)
  d38 <- cell "D38" (d36 `subtractNotBelowZero` taxable)
  d39 <- cell "D39" (d35 `subtractNotBelowZero` d38)
  d40 <- cell "D40" (d39 .*. rate 0.25)
  d41 <- cell "D41" (sumOf [d21, d22, d30, d33, d39])
  d42 <- cell "D42" (whenPositive (fromD "L18") (taxable `subtractNotBelowZero` d41))
  d43 <- cell "D43" (d42 .*. rate 0.28)
  d44 <- cell "D44" (tax d21)
  d45 <- cell "D45" (sumOf [d31, d34, d40, d43, d44])
  d47 <- cell "D47" (smallerOf d45 ordinary)
  pure (ifPos (fromD "Preferential") (ifPos special d47 q25) ordinary)

-- Form 6251 page 2. Lines 20 and 27 use regular-tax worksheet lines.
-- https://www.irs.gov/pub/irs-pdf/f6251.pdf
-- https://www.irs.gov/pub/irs-dft/i6251--dft.pdf Part III
partIII :: (Expr Dollars -> Expr Dollars) -> Expr Dollars -> FormBuilder (Expr Dollars)
partIII flat taxable = do
  let cell k = interior k ""
      regular k = importForm (lineRef "us_1040" k)
      choose = ifPos (fromD "Special")
  a13 <- cell "A13" (choose (regular "D13") (regular "Q4"))
  a14 <- cell "A14" (fromD "L19")
  a15 <- cell "A15" (choose (smallerOf (a13 .+. a14) (regular "Q4")) a13)
  a16 <- cell "A16" (smallerOf taxable a15)
  a17 <- cell "A17" (taxable .-. a16)
  a18 <- cell "A18" (flat a17)
  a19 <- cell "A19" zeroTop
  a20 <- cell "A20" (choose (regular "D14") (regular "Q5"))
  a21 <- cell "A21" (a19 `subtractNotBelowZero` a20)
  a22 <- cell "A22" (smallerOf taxable a13)
  a23 <- cell "A23" (smallerOf a21 a22)
  a24 <- cell "A24" (a22 .-. a23)
  a25 <- cell "A25" fifteenTop
  a27 <- cell "A27" (choose (regular "D21") (regular "Q5"))
  a28 <- cell "A28" (a21 .+. a27)
  a29 <- cell "A29" (a25 `subtractNotBelowZero` a28)
  a30 <- cell "A30" (smallerOf a24 a29)
  a31 <- cell "A31" (a30 .*. rate 0.15)
  a32 <- cell "A32" (a23 .+. a30)
  a33 <- cell "A33" (a22 `subtractNotBelowZero` a32)
  a34 <- cell "A34" (a33 .*. rate 0.20)
  a35 <- cell "A35" (sumOf [a17, a32, a33])
  a36 <- cell "A36" (ifPos a14 (taxable `subtractNotBelowZero` a35) (dollars 0))
  a37 <- cell "A37" (a36 .*. rate 0.25)
  a38 <- cell "A38" (sumOf [a18, a31, a34, a37])
  a39 <- cell "A39" (flat taxable)
  a40 <- cell "A40" (smallerOf a38 a39)
  pure (ifPos (fromD "Preferential") a40 a39)
