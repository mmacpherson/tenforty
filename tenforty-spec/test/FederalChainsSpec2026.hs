module FederalChainsSpec2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import FederalChains2026
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec

spec :: Spec
spec = describe "2026 private federal chains" $ do
  it "rejects a missing producer before resolution" $
    case form "consumer" 2026 $ do
      _ <- keyOutput "L2" "care" "Care credit" (importForm (lineRef "us_form_2441" "L11"))
      outputs ["L2"] of
      Left err -> expectationFailure (show err)
      Right consumer -> assemble [consumer] `shouldSatisfy` isLeft
  it "carries Form 2441 through Schedule 3 into the saver limit" $
    checkRows creditChain "credit-chain.csv" 7 credit
  it "carries Schedule SE earnings to Form 8959 line 13 separately from RRTA" $
    checkRows earningsChain "se-chain.csv" 8 earnings

type Row = Map.Map String String

checkRows :: Either String Chain -> FilePath -> Int -> (Chain -> Row -> Expectation) -> Expectation
checkRows built name count check = case built of
  Left err -> expectationFailure err
  Right chain -> do
    contents <- readFile ("../tests/fixtures/federal-chains-2026/" ++ name)
    let records = [map T.unpack (T.splitOn "," (T.pack row)) | row <- lines contents]
    case records of
      [] -> expectationFailure ("Empty fixture " ++ name)
      header : cases -> do
        length cases `shouldBe` count
        forM_ cases $ \row -> do
          length row `shouldBe` length header
          check chain (Map.fromList (zip header row))

-- Check that dropping even an explicit zero fails before evaluation.
run :: Chain -> FilingStatus -> [(T.Text, Double)] -> ((String -> Double) -> Expectation) -> Expectation
run chain status amounts check = do
  let inputs = Map.fromList amounts
      g = graph chain
      value label = case findNodeByName (cgNodes g) label of
        Nothing -> error ("Missing line " ++ label)
        Just _ -> evalGraphWithInputs g status inputs label
  forM_ (Map.keys inputs) $ \k -> prepare chain (Map.delete k inputs) `shouldSatisfy` isLeft
  prepare chain inputs `shouldBe` Right inputs
  check value

checkLines :: Row -> (String -> Double) -> String -> String -> [String] -> Expectation
checkLines row value source target labels = forM_ labels $ \label -> do
  let expected = read (row Map.! (source ++ label))
      actual = value (target ++ label)
  unless (abs (actual - expected) <= 1e-9) $
    expectationFailure (show (row Map.! "id", target ++ label, expected, actual))

credit :: Chain -> Row -> Expectation
credit chain row = do
  let amount k = read (row Map.! k)
      inputs =
        [ ("shared_AGI", amount "agi"),
          ("shared_Tax18", amount "tax18"),
          ("shared_S1", amount "S1"),
          ("shared_S6l", amount "S6l"),
          ("us_form_2441_L4", amount "earned"),
          ("us_form_2441_Spouse", amount "spouse_earned"),
          ("us_form_2441_Persons", amount "persons"),
          ("us_form_2441_L2d", amount "expenses"),
          ("us_form_8880_L2a", amount "deferral_a"),
          ("us_form_8880_L2b", amount "deferral_b"),
          ("us_form_8880_S3", amount "S3"),
          ("us_form_8880_S6d", amount "S6d"),
          ("us_form_8880_L1a", 0),
          ("us_form_8880_L1b", 0),
          ("us_form_8880_Shared", 0),
          ("us_form_8880_OnlyA", 0),
          ("us_form_8880_OnlyB", 0)
        ]
  row Map.! "status" `shouldBe` "mfj"
  run chain MarriedJoint inputs $ \value -> do
    checkLines row value "care_" "us_form_2441_" ["L6", "L9a", "L10", "L11"]
    value "us_form_2441_L11" `shouldBe` amount "S2"
    checkLines row value "saver_" "us_form_8880_" ["L7", "L10", "L11", "L12"]

earnings :: Chain -> Row -> Expectation
earnings chain row = do
  let amount k = read (row Map.! k)
      inputs =
        [ ("us_schedule_se_L2", amount "se_profit"),
          ("us_schedule_se_L8a", amount "ss_wages"),
          ("us_form_8959_L1", amount "medicare_wages"),
          ("us_form_8959_L8", amount "rrta"),
          ("us_form_8959_L2", 0),
          ("us_form_8959_L3", 0)
        ]
      status = case row Map.! "status" of
        "single" -> Single
        "mfj" -> MarriedJoint
        "mfs" -> MarriedSeparate
        bad -> error bad
  run chain status inputs $ \value -> do
    checkLines row value "SE_" "us_schedule_se_" ["L4a"]
    let remaining = ["L6", "L9", "L10", "L11", "L12", "L13"]
        completed = if value "us_schedule_se_L6" > 0 then Just remaining else Nothing
    case completed of
      Nothing -> do
        row Map.! "SE_stop" `shouldBe` "1"
        forM_ remaining $ \k -> row Map.! ("SE_" ++ k) `shouldBe` ""
      Just labels -> do
        row Map.! "SE_stop" `shouldBe` "0"
        checkLines row value "SE_" "us_schedule_se_" labels
    checkLines row value "F8959_" "us_form_8959_" ["L7", "L11", "L12", "L13", "L16", "L17", "L18"]
