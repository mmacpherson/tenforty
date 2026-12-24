module Form6251Spec2026 (spec) where

import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (Ordinary))
import USForm6251_2026 (prepare6251)
import WageAdmission2026
import WagePolicy2026 (Household (OneOwner))
import WageReturn2026 (prepareWages)

type Row = Map.Map String String

type Prepared = (ComputationGraph, Map.Map T.Text Double)

examples :: String -> Int -> (Row -> Expectation) -> Expectation
examples name count check = do
  contents <- readFile ("../tests/fixtures/form6251-2026/" ++ name)
  let records = map (map T.unpack . T.splitOn "," . T.pack) (lines contents)
  case records of
    header : rows -> do
      length rows `shouldBe` count
      forM_ rows $ \row -> do
        length row `shouldBe` length header
        check (Map.fromList (zip header row))
    [] -> expectationFailure "Empty Form 6251 fixture"

amount :: Row -> String -> Double
amount row key = read (row Map.! key)

checkLine :: Prepared -> String -> Double -> Expectation
checkLine (g, values) label expected = do
  findNodeByName (cgNodes g) label `shouldNotBe` Nothing
  let actual = evalGraphWithInputs g Single values label
  unless (abs (actual - expected) <= 1e-8) $
    expectationFailure (show (label, expected, actual))

spec :: Spec
spec = describe "2026 Form 6251, Single, first rate band" $ do
  let facts = Map.fromList [(x, True) | x <- [minBound .. maxBound]]
      ruledOut = Map.fromList [(x, True) | x <- [minBound .. maxBound]]
      request x = WageRequest (Just Single) (Just Ordinary) facts ruledOut (Just x) (Just (min x 200000))
      labels = ["A1a", "A1b", "A2a", "A4", "A5", "A6", "A7", "A9", "A10", "A11"]
      isolated row = prepare6251 (amount row "wages") (amount row "L16")
  it "matches every isolated line through the last cent of the supported band" $
    examples "cases.csv" 23 $ \row ->
      if row Map.! "A7" == ""
        then isolated row `shouldSatisfy` isLeft
        else case isolated row of
          Left err -> expectationFailure err
          Right prepared -> forM_ labels $ \key -> checkLine prepared key (amount row key)
  it "computes AMT and total tax on the admitted rows and refuses the others" $
    examples "cases.csv" 23 $ \row -> do
      let wages = amount row "wages"
          result = admitWages (request wages)
      if wages < 19540 || wages > 200000
        then result `shouldSatisfy` isLeft
        else case result of
          Left err -> expectationFailure err
          Right prepared -> do
            forM_ (["L15", "L16", "L24a"] ++ labels) $ \key -> do
              let node = case key of
                    "A2a" -> "wages_L12e"
                    'A' : _ -> "us_form_6251_" ++ key
                    _ -> "us_1040_" ++ key
              checkLine prepared node (amount row key)
            checkLine prepared "us_1040_L17" (amount row "A11")
  it "carries positive AMT to line 17 and refuses the synthetic return" $
    examples "synthetic.csv" 1 $ \row -> do
      let regular = amount row "L16"
      case isolated row of
        Left err -> expectationFailure err
        Right prepared -> forM_ labels $ \key -> checkLine prepared key (amount row key)
      case prepareWages (Just Single) (Just Ordinary) facts (Just (amount row "wages")) of
        Left err -> expectationFailure err
        Right (g, values) -> case findNodeByName (cgNodes g) "us_1040_L16" of
          Nothing -> expectationFailure "Missing regular tax"
          Just nid -> do
            let replace n = n {nodeOp = OpLiteral (toRational regular)}
                altered = (g {cgNodes = Map.adjust replace nid (cgNodes g)}, values)
            checkLine altered "us_form_6251_A11" (amount row "A11")
            checkLine altered "us_schedule_2_L3" (amount row "A11")
            checkLine altered "us_1040_L17" (amount row "A11")
            checkLine altered "us_1040_L24a" (amount row "A9")
            checkResults OneOwner altered `shouldBe` Left "Nonzero Form 6251 line 11"

  it "fails on cyclic or dangling operands instead of reading zero" $ do
    (g, values) <- either fail pure (admitWages (request 50000))
    Just nid <- pure (findNodeByName (cgNodes g) "us_1040_L17")
    let probe ref = do
          let altered = g {cgNodes = Map.adjust (\n -> n {nodeOp = OpNeg ref}) nid (cgNodes g)}
          evaluate (evalGraphWithInputs altered Single values "us_1040_L24a")
    probe nid `shouldThrow` anyErrorCall
    probe (-1) `shouldThrow` anyErrorCall
