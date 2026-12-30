-- | At most one W-2 per spouse and one Schedule C per active owner, including net investment gains. Line 24a estimates total tax,
-- not a refund or balance due. These are supplied facts, not eligibility tests.
-- Form 1040 (2026), pp. 1–2, lines 1a, 1z, 9 and 12e
-- https://www.irs.gov/pub/irs-pdf/f1040.pdf
-- Rev. Proc. 2025-32 §4.14, basic standard deduction
-- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf
module WageForms2026 (wageForms, retirementInputs, excludedInputs, boxInputs, boxDescriptors, requiredBoxes, connectInputs) where

import AZForm140_2026 (arizonaInputs)
import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import GAForm500_2026 (georgiaInputs)
import IAForm1040_2026 (iowaInputs)
import INFormIT40_2026 (indianaInputs)
import NJ1040_2026 (njInputs)
import Refundable2026 (refundable)
import TenForty
import US1040Core_2026 (ordinary1040With)
import USForm2441_2026 (wageCare)
import USForm6251_2026 (wageAMT)
import USForm8812_2026 (wageCredits)
import USForm8880_2026 (usForm8880_2026)
import USForm8889_2026 (wageHSA)
import USForm8959_2026 (usForm8959_2026)
import USForm8960_2026 (investmentTax)
import USForm8995_2026 (simpleBusiness)
import USSchedule1A_2026 (schedule1A)
import USScheduleA_2026 (itemizedDeductions, itemizedInputs)
import USScheduleD_2026 (gainInputs, regularTax, scheduleD)
import USScheduleR_2026 (ageCredit)
import USScheduleSE_2026 (earningsFloor, scheduleSEFor, usScheduleSE_2026)
import VAForm760_2026 (virginiaInputs)
import WagePolicy2026 (Household (..), box1Floor, investmentLimit, seCeiling, seMinimum)

-- Replace an input only in the local copy of the form. All actual
-- calculations still come from the same modules as the isolated tests.
connectInputs :: Form -> [(LineId, LineRef Dollars)] -> Either LineId Form
connectInputs frm links = do
  forM_ links $ \(lid, _) ->
    unless (lid `elem` map lineId (formInputs frm)) (Left lid)
  let redirect ln = case lookup (lineId ln) links of
        Nothing -> ln
        Just src -> ln {lineType = LineComputed (importForm src), lineImportance = Interior}
  pure frm {formLineMap = Map.map redirect (formLineMap frm)}

wageForms :: [(FilePath, Either FormError Form)]
wageForms =
  [ ("wages_2026.json", wageLines),
    ("us_schedule_d_2026.json", scheduleD >>= wire [("Qualified", lineRef "wages" "L3a")]),
    ("us_schedule_b_2026.json", scheduleB),
    ("us_form_8959_2026.json", usForm8959_2026 >>= wire [("L1", lineRef "wages" "Medicare"), ("SE6", lineRef "us_schedule_1" "Earnings")]),
    ("us_1040_2026.json", core >>= wire [("L9", lineRef "wages" "L9"), ("L10", lineRef "us_schedule_1" "L26"), ("L12e", lineRef "us_schedule_a" "Applied"), ("L13a", lineRef "us_schedule_1a" "L44"), ("L13b", lineRef "us_form_8995" "Applied"), ("L19", lineRef "us_form_8812" "L14"), ("L20", lineRef "us_schedule_3" "L8"), ("L23", lineRef "us_schedule_2" "L21")]),
    ("us_form_6251_2026.json", wageAMT),
    ("us_schedule_2_2026.json", schedule),
    ("us_form_2441_2026.json", wageCare >>= wire [("L4", lineRef "wages" "EarnedA"), ("Spouse", lineRef "wages" "EarnedB"), ("L7", lineRef "us_1040" "L11a"), ("Tax18", lineRef "us_1040" "L18")]),
    ("us_form_8812_2026.json", wageCredits >>= wire [("Credits", lineRef "us_schedule_3" "L8"), ("L1", lineRef "us_1040" "L11a"), ("Tax18", lineRef "us_1040" "L18")]),
    ("us_form_8880_2026.json", usForm8880_2026 >>= wire [("S2", lineRef "us_schedule_3" "L2"), ("S6d", lineRef "us_schedule_r" "L22"), ("L8", lineRef "us_1040" "L11a"), ("Tax18", lineRef "us_1040" "L18")]),
    ("us_schedule_3_2026.json", credits),
    ("us_form_8889_2026.json", wageHSA),
    ("us_schedule_1_2026.json", adjustments),
    ("us_schedule_se_2026.json", usScheduleSE_2026 >>= wire [("L2", lineRef "us_schedule_1" "FirstBusiness")]),
    ("us_schedule_se_b_2026.json", scheduleSEFor "us_schedule_se_b" >>= wire [("L2", lineRef "us_schedule_1" "SecondBusiness")]),
    ("se_scope_2026.json", seScope),
    ("us_form_8960_2026.json", investmentTax),
    ("us_schedule_a_2026.json", itemizedDeductions),
    ("us_schedule_r_2026.json", ageCredit),
    ("us_form_8995_2026.json", simpleBusiness),
    ("refunds_2026.json", refundable),
    ("us_schedule_1a_2026.json", schedule1A)
  ]
  where
    wire links frm = case connectInputs frm links of
      Left lid -> Left (UndefinedLine lid lid)
      Right wired -> Right wired
    core =
      ordinary1040With ["Q4", "Q5", "D13", "D14", "D21"] regularTax $
        interior "L17" "additional_income_tax" (importForm (lineRef "us_schedule_2" "L3") .+. dollars 0)
    -- https://www.irs.gov/pub/irs-pdf/f1040s3.pdf lines 2, 4 and 8.
    credits = form "us_schedule_3" 2026 $ do
      l2 <- keyOutput "L2" "care" "Dependent care credit" (importForm (lineRef "us_form_2441" "L11") .+. dollars 0)
      l4 <- interior "L4" "saver_credit" (importForm (lineRef "us_form_8880" "L12") .+. dollars 0)
      r <- interior "L6d" "elderly" (importForm (lineRef "us_schedule_r" "L22"))
      _ <- keyOutput "L8" "credits" "Nonrefundable credits" (sumOf [l2, l4, r])
      outputs ["L2", "L8"]
    -- https://www.irs.gov/pub/irs-pdf/f1040s1.pdf lines 3, 10, 13, 15 and 26.
    -- Require both wages and AGI outside the no-child EIC range until
    -- the final instructions establish how to combine the two.
    -- Each earner uses their own wage base before the return combines amounts.
    combinedSE k = importForm (lineRef "us_schedule_se" k) .+. importForm (lineRef "us_schedule_se_b" k)
    adjustments = form "us_schedule_1" 2026 $ do
      first <- keyInput "FirstBusiness" "profit" "First business Schedule C line 31"
      second <- keyInput "SecondBusiness" "profit" "Second business Schedule C line 31"
      profit <- keyOutput "L3" "business" "Total Schedule C profit" (first .+. second)
      _ <- keyOutput "Earnings" "se_earnings" "Combined Schedule SE line 6 for Form 8959" (combinedSE "L6")
      -- Final Schedule E line 41 is supplied net of any disallowed losses.
      rent <- keyInput "L5" "rental" "Allowed rental income or loss"
      unemployment <- keyInput "L7" "unemployment" "Unemployment compensation"
      other <- keyInput "L8z" "other" "Other income"
      net <- keyInput "NetOther" "net" "Supplied noninvestment contribution to Schedule 1 line 9"
      l9 <- interior "L9" "total_other" (other .+. net)
      _ <- keyOutput "L10" "other_income" "Additional income" (sumOf [profit, rent, unemployment, l9])
      l13 <- interior "L13" "hsa" (importForm (lineRef "us_form_8889" "Deduction") .+. dollars 0)
      l15 <- interior "L15" "half_se" (combinedSE "L13")
      _ <- keyOutput "L26" "adjustments" "Adjustments to income" (l13 .+. l15)
      let threshold h = dollars (fromIntegral (box1Floor h))
          single = threshold OneOwner
          cutoff = byStatusE (byStatus single (threshold TwoOwners) (dollars 0) single single)
      _ <- keyOutput "LowAGI" "eic" "AGI below verified EIC floor" (cutoff `subtractNotBelowZero` importForm (lineRef "us_1040" "L11a"))
      outputs ["L7", "FirstBusiness", "SecondBusiness", "Earnings", "L3", "L5", "L8z", "L9", "L10", "L15", "L26", "LowAGI"]
    schedule = form "us_schedule_2" 2026 $ do
      -- https://www.irs.gov/pub/irs-pdf/f1040s2.pdf lines 1a, 2–4, 6, 11, 15, 17b, 17d, 20–21.
      -- Only controls supply line 1a. Withholding on one
      -- spouse's W-2 goes to 1040 line 25c, outside this endpoint.
      repayment <- keyInput "L1a" "repayment" "Excess advance premium tax credit repayment"
      l2 <- interior "L2" "amt" (importForm (lineRef "us_form_6251" "A11"))
      _ <- keyOutput "L3" "additional_tax" "Additional income tax" (repayment .+. l2)
      l4 <- interior "L4" "se_tax" (combinedSE "L12")
      l11 <- interior "L11" "medicare_se" (importForm (lineRef "us_form_8959" "L18"))
      niit <- interior "L6" "niit" (importForm (lineRef "us_form_8960" "L17"))
      l15 <- interior "L15" "subtotal" (sumOf [l4, niit, l11])
      l17b <- interior "L17b" "medicare" (importForm (lineRef "us_form_8959" "L12"))
      l17d <- interior "L17d" "medicare_total" (l17b .+. dollars 0)
      l20 <- interior "L20" "subtotal_two" (l17d .+. dollars 0)
      _ <- keyOutput "L21" "other_taxes" "Other taxes" (l15 .+. l20)
      outputs ["L1a", "L3", "L21"]

retirementInputs, excludedInputs, boxInputs :: [Text]
retirementInputs = ["wages_L6a", "wages_GrossIRA", "wages_L4b", "wages_GrossPension", "wages_L5b", "us_schedule_1_L7"]
excludedInputs = georgiaInputs ++ iowaInputs ++ arizonaInputs ++ virginiaInputs ++ indianaInputs ++ njInputs ++ retirementInputs ++ ["wages_Claimable", "refunds_Apart", "refunds_Agreement", "refunds_Homes", "refunds_SeparateEIC", "refunds_EICChildren", "refunds_Barred", "us_form_8812_AutoLimit"] ++ gainInputs ++ itemizedInputs ++ ["us_schedule_r_Apart", "us_schedule_1_NetOther", "us_form_6251_A2i", "us_schedule_2_L1a", "us_form_8995_Active", "us_form_8995_One", "us_form_8995_SSTB", "us_form_8995_Paid", "us_form_8995_UBIA", "us_schedule_1_L5", "us_schedule_1_L8z", "wages_L2a", "us_1040_L12f", "us_1040_L24b"] ++ ["us_schedule_1a_" <> k | k <- ["L4a", "L16a", "L28a", "Filer65", "Spouse65"]] ++ ["wages_FilerBlind", "wages_SpouseBlind"] ++ ["us_form_8959_" <> k | k <- ["L2", "L3", "L8"]] ++ ["us_form_8880_" <> k | k <- ["S1", "S3", "S6l"]] ++ ["us_form_2441_S3L1", "us_form_2441_S3L6l"]
boxInputs = requiredBoxes TwoOwners

data Owner = Primary | Spouse deriving (Eq)

data WageBox = Box1 | Box5

-- Order matches the prepared amounts for each household. The logical keys
-- stay separate from verbose node names, which the compiler may shorten.
boxes :: [(LineId, Owner, WageBox)]
boxes = [("First", Primary, Box1), ("Second", Spouse, Box1), ("FirstMed", Primary, Box5), ("SecondMed", Spouse, Box5)]

boxKey :: LineId -> Text
boxKey lid = "wages_" <> unLineId lid

requiredBoxes :: Household -> [Text]
requiredBoxes h = [boxKey lid | (lid, owner, _) <- boxes, h == TwoOwners || owner == Primary]

boxDescriptors :: Form -> Either String (Map.Map Text (Text, Int))
boxDescriptors wages = Map.fromList <$> traverse checked boxes
  where
    checked (lid, owner, box) = do
      let who = case owner of
            Primary -> "primary"
            Spouse -> "spouse"
          (number, name, target, other) = case box of
            Box1 -> (1, who, "L9", "Medicare")
            Box5 -> (5, who <> "_medicare", "Medicare", "L9")
      unless
        ( (lid, name) `elem` [(lineId ln, lineName ln) | ln <- formInputs wages]
            && reachesLine wages lid target
            && not (reachesLine wages lid other)
        )
        $ Left ("Invalid W-2 binding: " ++ show lid)
      pure (boxKey lid, (who, number))

-- Schedule B (2026), parts I and II. One domestic payer of each kind.
-- https://www.irs.gov/pub/irs-pdf/f1040sb.pdf
-- Lines 4 and 6 carry to Form 1040 even below the Part III threshold.
scheduleB :: Either FormError Form
scheduleB = form "us_schedule_b" 2026 $ do
  interest <- keyInput "L1" "interest" "1099-INT box 1"
  dividends <- keyInput "L5" "ordinary" "1099-DIV box 1a"
  total <- interior "L2" "total_interest" (interest .+. dollars 0)
  excluded <- interior "L3" "excluded" (dollars 0)
  _ <- keyOutput "L4" "taxable_interest" "Taxable interest" (total .-. excluded)
  _ <- keyOutput "L6" "dividends" "Ordinary dividends" (dividends .+. dollars 0)
  outputs ["L4", "L6"]

wageLines :: Either FormError Form
wageLines = form "wages" 2026 $ do
  a <- keyInput "First" "primary" "Primary W-2 box 1"
  b <- keyInput "Second" "spouse" "Spouse W-2 box 1"
  c <- keyInput "FirstMed" "primary_medicare" "Primary W-2 box 5"
  d <- keyInput "SecondMed" "spouse_medicare" "Spouse W-2 box 5"
  let joint x y = byStatusE (byStatus x y x x x)
      combine x y = joint x (x .+. y)
  -- Draft Pub 503 p. 12 includes Schedule C profit below the SE filing
  -- floor. Each owner subtracts only that owner's Schedule SE line 13.
  let earned pay owner se = (pay .+. importForm (lineRef "us_schedule_1" owner)) .-. importForm (lineRef se "L13")
  earnedA <- keyOutput "EarnedA" "earned_a" "Primary earned income" (earned a "FirstBusiness" "us_schedule_se")
  _ <- keyOutput "EarnedB" "earned_b" "Spouse earned income" (earned b "SecondBusiness" "us_schedule_se_b")
  wages <- interior "L1a" "wages" (combine a b)
  total <- interior "L1z" "earned" wages
  exempt <- keyInput "L2a" "exempt_interest" "Tax-exempt interest outside private activity bonds"
  interest <- interior "L2b" "interest" (importForm (lineRef "us_schedule_b" "L4") .+. dollars 0)
  _ <- keyInput "L3a" "qualified" "1099-DIV box 1b"
  dividends <- interior "L3b" "dividends" (importForm (lineRef "us_schedule_b" "L6") .+. dollars 0)
  -- Draft i1040 pp. 29-32. Fully taxable distributions leave the gross
  -- line blank (numeric zero). Keep the supplied gross for verification.
  ira <- keyInput "GrossIRA" "gross_ira" "IRA distributions"
  taxableIRA <- keyInput "L4b" "taxable_ira" "Taxable IRA distributions"
  pension <- keyInput "GrossPension" "gross_pension" "Pensions and annuities"
  taxablePension <- keyInput "L5b" "taxable_pension" "Taxable pensions and annuities"
  let reported gross taxable = ifPos (gross .-. taxable) gross (dollars 0)
  _ <- interior "L4a" "ira" (reported ira taxableIRA)
  _ <- interior "L5a" "pension" (reported pension taxablePension)
  l8 <- interior "L8" "other_income" (importForm (lineRef "us_schedule_1" "L10"))
  let investment = interest .+. dividends
      limit = byStatusE (fmap (dollars . fromIntegral . investmentLimit) (byStatus OneOwner TwoOwners Separate Head Survivor))
      gain = importForm (lineRef "us_schedule_d" "Allowed")
  -- 1040 instructions (draft), p. 35. Pub 915 Worksheet 1 includes an
  -- extra line for exclusions, zero for these households.
  benefits <- keyInput "L6a" "benefits" "Household SSA-1099 box 5"
  half <- interior "SS2" "half" (benefits .*. rate 0.5)
  other <- interior "SS3" "income" (sumOf [total, investment, taxableIRA, taxablePension, gain, l8])
  combined <- interior "SS5" "combined" (sumOf [half, other, exempt])
  let adjustments = importForm (lineRef "us_schedule_1" "L26")
      apart = importForm (lineRef "us_schedule_r" "Apart")
      separate x = byStatusE (byStatus (dollars 0) (dollars 0) x (dollars 0) (dollars 0))
  box <- interior "L6d" "apart" (separate apart)
  netIncome <- interior "SS7" "net" (combined `subtractNotBelowZero` adjustments)
  threshold <- interior "SS8" "base" (joint (dollars 25000) (dollars 32000))
  excess <- interior "SS9" "excess" (netIncome `subtractNotBelowZero` threshold)
  width <- interior "SS10" "width" (joint (dollars 9000) (dollars 12000))
  upper <- interior "SS11" "upper" (excess `subtractNotBelowZero` width)
  lower <- interior "SS12" "lower" (smallerOf excess width)
  firstTier <- interior "SS13" "first" (lower .*. rate 0.5)
  limited <- interior "SS14" "limited" (smallerOf half firstTier)
  secondTier <- interior "SS15" "second" (upper .*. rate 0.85)
  beforeCap <- interior "SS16" "before_cap" (ifPos (separate (dollars 1) .-. box) (netIncome .*. rate 0.85) (limited .+. secondTier))
  ceiling85 <- interior "SS17" "cap" (benefits .*. rate 0.85)
  taxable <- interior "L6b" "taxable_benefits" (smallerOf beforeCap ceiling85)
  _ <- keyOutput "Untaxed" "benefits" "Untaxed Social Security for Schedule R" (benefits .-. taxable)
  income <- keyOutput "L9" "income" "Total income" (other .+. taxable)
  _ <- keyOutput "OverNIIT" "" "Outside the zero NIIT range" (ifPos investment (income `subtractNotBelowZero` limit) (dollars 0))
  -- https://www.irs.gov/pub/irs-pdf/f1040s.pdf p. 4, line 12e chart.
  blind <- keyInput "FilerBlind" "filer_blind" "Filer blind"
  spouseBlind <- keyInput "SpouseBlind" "spouse_blind" "Spouse blind"
  let age k = importForm (lineRef "us_schedule_1a" k)
      base = byStatusE (fmap dollars (byStatus 16100 32200 16100 24150 32200))
      extra = byStatusE (fmap rate (byStatus 2050 1650 1650 2050 1650))
  boxCount <- interior "L12d" "boxes" (sumOf [age "Filer65", blind, age "Spouse65", spouseBlind])
  -- Draft 1040 instructions p. 38. Only the primary filer can be
  -- claimable here. Schedule 1 lines 6, 8r, 8t and 8u are excluded.
  claimable <- keyInput "Claimable" "claimable" "Line 12a filer"
  dep2 <- interior "Dep2" "earned_limit" (greaterOf (dollars 1350) (earnedA .+. dollars 450))
  dep3 <- interior "Dep3" "basic" base
  dep4a <- interior "Dep4a" "limited" (smallerOf dep2 dep3)
  addition <- interior "Dep4b" "addition" (boxCount .*. extra)
  _ <- keyOutput "L12e" "deduction" "Standard deduction" (ifPos claimable dep4a dep3 .+. addition)
  _ <- keyOutput "Medicare" "combined" "Form 8959 line 1" (combine c d)
  outputs ["L5b", "L6b", "FilerBlind", "SpouseBlind", "Untaxed", "L3a", "EarnedA", "EarnedB", "L1z", "L2a", "L9", "L12e", "Medicare", "OverNIIT"]

-- | Development admission only. Form 1040 line 13b is supplied, never
-- inferred. See tests/fixtures/se-households-2026/evidence.md for the
-- provisional stipulation and the limits on this single-business case.
seScope :: Either FormError Form
seScope = form "se_scope" 2026 $ do
  supplied <- keyInput "Supplied" "provisional_qbi" "Provisional Form 1040 line 13b"
  let profit = importForm (lineRef "us_schedule_1" "L3")
      perBusiness f = f "FirstBusiness" "us_schedule_se" .+. f "SecondBusiness" "us_schedule_se_b"
      shortfall key schedule = ifPos (importForm (lineRef "us_schedule_1" key)) (floorSE `subtractNotBelowZero` importForm (lineRef schedule "L6")) (dollars 0)
      standard = importForm (lineRef "us_1040" "L12e")
      wages = importForm (lineRef "wages" "L1z")
      threshold = byStatusE (fmap (dollars . fromIntegral . seCeiling) (byStatus OneOwner TwoOwners OneOwner Head OneOwner))
      -- Mixed admission establishes the no-child EIC floor on box 1
      -- and AGI. SE must still reach the regular Schedule SE line 4c floor.
      floorSE = ifPos wages (dollars (fromIntegral earningsFloor)) (dollars (fromIntegral (box1Floor OneOwner)))
      active x = ifPos profit x (dollars 0)
  before <- interior "Before" "pre_qbi" (importForm (lineRef "us_1040" "L11a") .-. standard)
  -- Rev. Proc. 2025-32 §§4.06, 4.26, 2.12. The SE earnings floor
  -- supplements the AGI guard. It is a scope restriction, not an EIC test.
  _ <- keyOutput "LowSE" "earnings" "Earnings below scope" (perBusiness shortfall)
  _ <- keyOutput "Ceiling" "threshold" "Above QBI threshold" (active (before `subtractNotBelowZero` threshold))
  let basis = perBusiness $ \key schedule -> importForm (lineRef "us_schedule_1" key) .-. importForm (lineRef schedule "L13")
      cap = basis .+. wages .-. standard
      stipulated = smallerOf basis cap .*. rate 0.2
      difference = (supplied `subtractNotBelowZero` stipulated) .+. (stipulated `subtractNotBelowZero` supplied)
  _ <- keyOutput "Minimum" "minimum" "Minimum deduction could apply" (active (dollars (fromIntegral seMinimum) `subtractNotBelowZero` stipulated))
  _ <- keyOutput "Mismatch" "mismatch" "Supplied line 13b disagrees" (ifPos profit difference supplied)
  outputs ["Supplied", "LowSE", "Ceiling", "Minimum", "Mismatch"]
