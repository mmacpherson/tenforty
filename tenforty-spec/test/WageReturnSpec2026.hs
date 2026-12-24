module WageReturnSpec2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (..))
import WageReturn2026

spec :: Spec
spec = describe "2026 single W-2 arithmetic through total tax" $ do
  let facts = Map.fromList [(k, True) | k <- [minBound .. maxBound]]
      ordinary = prepareWages (Just Single) (Just Ordinary)
      wages = Just 50000
  it "refuses omitted and contrary household facts" $ do
    ordinary facts wages `shouldSatisfy` isRight
    forM_ (Map.keys facts) $ \k -> do
      ordinary (Map.delete k facts) wages `shouldSatisfy` isLeft
      ordinary (Map.insert k False facts) wages `shouldSatisfy` isLeft
  it "requires Single and an affirmative ordinary route" $ do
    forM_ [Nothing, Just MarriedJoint, Just MarriedSeparate, Just HeadOfHousehold, Just QualifyingWidow] $ \status ->
      prepareWages status (Just Ordinary) facts wages `shouldSatisfy` isLeft
    forM_ [Nothing, Just Preferential, Just OtherWorksheet, Just Undetermined] $ \route ->
      prepareWages (Just Single) route facts wages `shouldSatisfy` isLeft
  it "requires positive finite wages" $
    forM_ [Nothing, Just 0, Just (-1), Just (0 / 0), Just (1 / 0)] $ \amount ->
      ordinary facts amount `shouldSatisfy` isLeft
  it "matches the independently derived W-2 examples" $ do
    records <- lines <$> readFile "../tests/fixtures/wages-2026/cases.csv"
    take 1 records `shouldBe` ["id,wages,L1a,L1z,L9,L11a,L12e,L15,L16,L24a"]
    length records `shouldBe` 22
    let targets = ["wages_L1a", "wages_L1z", "wages_L9", "us_1040_L11a", "wages_L12e", "us_1040_L15", "us_1040_L16", "us_1040_L24a"]
    forM_ (drop 1 records) $ \record ->
      case T.splitOn "," (T.pack record) of
        name : amount : fields -> do
          length fields `shouldBe` length targets
          case ordinary facts (Just (read (T.unpack amount))) of
            Left err -> expectationFailure err
            Right (g, values) -> do
              map Just (cgOutputs g) `shouldBe` [findNodeByName (cgNodes g) "us_1040_L24a"]
              forM_ (zip targets fields) $ \(label, expected) -> do
                findNodeByName (cgNodes g) label `shouldNotBe` Nothing
                let actual = evalGraphWithInputs g Single values label
                unless (abs (actual - read (T.unpack expected)) <= 1e-8) $
                  expectationFailure (show (name, label, expected, actual))
        _ -> expectationFailure ("Malformed example " ++ record)
