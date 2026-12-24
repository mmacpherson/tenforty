module WageAdmissionSpec2026 (spec) where

import Control.Monad (forM_)
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import TenForty (FilingStatus (..))
import Test.Hspec
import US1040Core_2026 (TaxRoute (..))
import WageAdmission2026

spec :: Spec
spec = describe "2026 single W-2 admission" $ do
  let confirmed = Map.fromList [(x, True) | x <- [minBound .. maxBound]]
      ruledOut = Map.fromList [(x, True) | x <- [minBound .. maxBound]]
      sample = WageRequest (Just Single) (Just Ordinary) confirmed ruledOut (Just 50000) (Just 52000)
      check request matcher = admitWages request `shouldSatisfy` matcher
  it "admits both endpoints and their inner cents, independently for boxes 1 and 5" $
    forM_ [19540, 19540.01, 90099.99, 90100, 90100.01, 199999.99, 200000] $ \wages ->
      forM_ [0, 0.01, 199999.99, 200000] $ \medicare ->
        case admitWages sample {box1 = Just wages, box5 = Just medicare} of
          Left err -> expectationFailure err
          Right (_, inputs) -> do
            Map.lookup "wages_First" inputs `shouldBe` Just wages
            Map.lookup "wages_FirstMed" inputs `shouldBe` Just medicare
  it "refuses outside cents and never substitutes box 1 for missing box 5" $ do
    forM_ [Nothing, Just 19539.99, Just 200000.01, Just (0 / 0), Just (1 / 0)] $ \amount ->
      check sample {box1 = amount} isLeft
    forM_ [Nothing, Just (-0.01), Just 200000.01, Just (0 / 0), Just (1 / 0)] $ \amount ->
      check sample {box5 = amount} isLeft
  it "requires every exclusion independently of the underlying household facts" $ do
    check sample isRight
    forM_ (Map.keys ruledOut) $ \key -> do
      check sample {exclusions = Map.delete key ruledOut} isLeft
      check sample {exclusions = Map.insert key False ruledOut} isLeft
  it "retains the household and method restrictions" $ do
    forM_ (Map.keys confirmed) $ \key -> do
      check sample {household = Map.delete key confirmed} isLeft
      check sample {household = Map.insert key False confirmed} isLeft
    forM_ [Nothing, Just MarriedJoint, Just MarriedSeparate, Just QualifyingWidow, Just HeadOfHousehold] $ \status ->
      check sample {filingStatus = status} isLeft
    forM_ [Nothing, Just Undetermined, Just Preferential, Just OtherWorksheet] $ \route ->
      check sample {taxRoute = route} isLeft
