-- | One W-2 per owner, ordinary route only. Line 24a estimates total tax,
-- not a refund or balance due. These are supplied facts, not eligibility tests.
-- Form 1040 (2026), pp. 1–2, lines 1a, 1z, 9 and 12e
-- https://www.irs.gov/pub/irs-pdf/f1040.pdf
-- Rev. Proc. 2025-32 §4.14, basic standard deduction
-- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf
module WageForms2026 (wageForms, excludedInputs, boxInputs, boxDescriptors, requiredBoxes, connectInputs) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty
import US1040Core_2026 (ordinary1040With)
import USForm6251_2026 (wageAMT)
import USForm8880_2026 (wageForm8880)
import USForm8959_2026 (usForm8959_2026)
import WagePolicy2026 (Household (..))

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
    ("us_form_8959_2026.json", usForm8959_2026 >>= wire [("L1", lineRef "wages" "Medicare")]),
    ("us_1040_2026.json", core >>= wire [("L9", lineRef "wages" "L9"), ("L12e", lineRef "wages" "L12e"), ("L20", lineRef "us_schedule_3" "L8"), ("L23", lineRef "us_schedule_2" "L21")]),
    ("us_form_6251_2026.json", wageAMT),
    ("us_schedule_2_2026.json", schedule),
    ("us_form_8880_2026.json", wageForm8880 >>= wire [("L8", lineRef "us_1040" "L11a"), ("Tax18", lineRef "us_1040" "L18")]),
    ("us_schedule_3_2026.json", credits)
  ]
  where
    wire links frm = case connectInputs frm links of
      Left lid -> Left (UndefinedLine lid lid)
      Right wired -> Right wired
    core =
      ordinary1040With $
        interior "L17" "additional_income_tax" (importForm (lineRef "us_schedule_2" "L3") .+. dollars 0)
    -- https://www.irs.gov/pub/irs-pdf/f1040s3.pdf lines 4 and 8.
    -- The only admitted credit is Form 8880. At either stop its
    -- contribution to Schedule 3 is zero.
    credits = form "us_schedule_3" 2026 $ do
      l4 <- interior "L4" "saver_credit" (importForm (lineRef "us_form_8880" "L12") .+. dollars 0)
      _ <- keyOutput "L8" "credits" "Nonrefundable credits" (l4 .+. dollars 0)
      outputs ["L8"]
    schedule = form "us_schedule_2" 2026 $ do
      -- https://www.irs.gov/pub/irs-pdf/f1040s2.pdf lines 2, 3, 17b, 21.
      -- Line 1z and other Part II taxes are excluded. Withholding on one
      -- spouse's W-2 goes to 1040 line 25c, outside this endpoint.
      l2 <- interior "L2" "amt" (importForm (lineRef "us_form_6251" "A11"))
      _ <- keyOutput "L3" "additional_tax" "Additional income tax" (l2 .+. dollars 0)
      l17b <- interior "L17b" "medicare" (importForm (lineRef "us_form_8959" "L12"))
      _ <- keyOutput "L21" "other_taxes" "Other taxes" (l17b .+. dollars 0)
      outputs ["L3", "L21"]

excludedInputs, boxInputs :: [Text]
excludedInputs = ["us_1040_" <> k | k <- ["L10", "L12f", "L13a", "L13b", "L19", "L24b"]] ++ ["us_form_8959_" <> k | k <- ["L2", "L3", "L8", "SE6"]] ++ ["us_form_8880_" <> k | k <- ["S1", "S2", "S3", "S6d", "S6l"]]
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

wageLines :: Either FormError Form
wageLines = form "wages" 2026 $ do
  a <- keyInput "First" "primary" "Primary W-2 box 1"
  b <- keyInput "Second" "spouse" "Spouse W-2 box 1"
  c <- keyInput "FirstMed" "primary_medicare" "Primary W-2 box 5"
  d <- keyInput "SecondMed" "spouse_medicare" "Spouse W-2 box 5"
  -- Joint admission has checked each amount is in whole cents. Restore the
  -- cent sum after binary addition solely to remove floating-point noise.
  -- This implements no tax rounding rule.
  let joint x y = byStatusE (byStatus x y x x x)
      combine x y = joint x $ roundE ((x .+. y) .*. rate 100) .*. rate 0.01
  wages <- interior "L1a" "wages" (combine a b)
  total <- interior "L1z" "earned" wages
  _ <- keyOutput "L9" "income" "Total income" total
  _ <- keyOutput "L12e" "deduction" "Basic standard deduction" (joint (dollars 16100) (dollars 32200))
  _ <- keyOutput "Medicare" "combined" "Form 8959 line 1" (combine c d)
  outputs ["L1z", "L9", "L12e", "Medicare"]
