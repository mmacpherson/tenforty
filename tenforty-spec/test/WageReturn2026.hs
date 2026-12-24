-- | Single W-2, ordinary route only. Line 24a estimates total tax,
-- not a refund or balance due. These are supplied facts, not eligibility tests.
-- Form 1040 (2026), pp. 1–2, lines 1a, 1z, 9 and 12e
-- https://www.irs.gov/pub/irs-pdf/f1040.pdf
-- Rev. Proc. 2025-32 §4.14, basic standard deduction
-- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf
module WageReturn2026 (Confirmation (..), prepareWages, checkHousehold, assembleWages) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import FederalChains2026 (assemble, connect, graph, prepare)
import TenForty
import US1040Core_2026 (TaxRoute (..), ordinary1040With)
import USForm6251_2026 (checkBand, wageAMT)

data Confirmation
  = Under65
  | NotBlind
  | NotClaimable
  | NoDependents
  | OneW2
  | WagesOnly
  | StandardDeduction
  | NoAdjustments
  | NoAdditionalDeductions
  | NoCredits
  | NoOtherTaxes
  | NoForm1062
  deriving (Bounded, Enum, Eq, Ord, Show)

prepareWages :: Maybe FilingStatus -> Maybe TaxRoute -> Map.Map Confirmation Bool -> Maybe Double -> Either String (ComputationGraph, Map.Map Text Double)
prepareWages status route facts box1 = do
  unless (status == Just Single) (Left "Require Single filing status")
  checkHousehold route facts
  wages <- maybe (Left "Missing W-2 box 1") Right box1
  unless (wages > 0 && not (isInfinite wages)) (Left "Require finite positive W-2 box 1")
  checkBand wages
  source <- either (Left . show) Right wageLines
  assembleWages source Nothing [("wages_L1a", wages)]

checkHousehold :: Maybe TaxRoute -> Map.Map Confirmation Bool -> Either String ()
checkHousehold route facts = do
  unless (route == Just Ordinary) (Left "Require ordinary tax route")
  forM_ [minBound .. maxBound] $ \confirmation ->
    unless (Map.lookup confirmation facts == Just True) (Left ("Require confirmation: " ++ show confirmation))

-- With a connected 8959, line 12 is the only possible Schedule 2
-- Part II amount. The railroad and self-employment inputs are zero.
assembleWages :: Form -> Maybe Form -> [(Text, Double)] -> Either String (ComputationGraph, Map.Map Text Double)
assembleWages source medicare inputs = do
  amt <- either (Left . show) Right wageAMT
  schedule <- either (Left . show) Right $ form "us_schedule_2" 2026 $ do
    -- Schedule 2 (2026) lines 2 and 3. Line 1z is excluded.
    -- https://www.irs.gov/pub/irs-pdf/f1040s2.pdf
    l2 <- interior "L2" "amt" (importForm (lineRef "us_form_6251" "A11"))
    _ <- keyOutput "L3" "additional_tax" "Additional income tax" (l2 .+. dollars 0)
    outputs ["L3"]
  core <-
    either (Left . show) Right $
      ordinary1040With $
        interior "L17" "additional_income_tax" (importForm (lineRef "us_schedule_2" "L3") .+. dollars 0)
  let fromWages = lineRef "wages"
      (forms, links, offsets) = case medicare of
        Nothing -> ([], [], [("us_1040_L23", 0)])
        Just m -> ([m], [("L23", lineRef "us_form_8959" "L12")], [])
  wired <- connect core ([("L9", fromWages "L9"), ("L12e", fromWages "L12e")] ++ links)
  chain <- assemble ([source] ++ forms ++ [wired, amt, schedule])
  let excluded = ["L10", "L12f", "L13a", "L13b", "L19", "L20", "L24b"]
  values <- prepare chain (Map.fromList (inputs ++ offsets ++ [("us_1040_" <> key, 0) | key <- excluded]))
  let compiled = graph chain
      isTotal k = maybe False ("us_1040_L24a_" `T.isPrefixOf`) (Map.lookup k (cgNodes compiled) >>= nodeName)
  case filter isTotal (cgOutputs compiled) of
    [total] -> pure (compiled {cgOutputs = [total]}, values)
    _ -> Left "Expected one Form 1040 line 24a output"

wageLines :: Either FormError Form
wageLines = form "wages" 2026 $ do
  box1 <- keyInput "L1a" "wages" "W-2 box 1"
  total <- interior "L1z" "earned" box1
  _ <- keyOutput "L9" "income" "Total income" total
  _ <- keyOutput "L12e" "deduction" "Basic standard deduction" (dollars 16100)
  outputs ["L1z", "L9", "L12e"]
