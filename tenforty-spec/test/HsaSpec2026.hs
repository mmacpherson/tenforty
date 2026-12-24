module HsaSpec2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import USForm8889_2026 (usForm8889_2026)

spec :: Spec
spec = describe "2026 Form 8889 Parts I and II" $
  case compileForm <$> usForm8889_2026 of
    Left err -> it "builds" $ expectationFailure (show err)
    Right graph -> do
      it "keeps the Schedule 1 deduction and income separate from the Schedule 2 tax" $ do
        gmYear (cgMeta graph) `shouldBe` 2026
        gmFormId (cgMeta graph) `shouldBe` "us_form_8889"
        cgImports graph `shouldBe` []
        forM_ ["L13", "L16", "L17b"] $ \label ->
          findNodeByName (cgNodes graph) label `shouldSatisfy` maybe False (`elem` cgOutputs graph)

      it "checks independent contribution, deduction and distribution cases" $ do
        csv <- readFile "../tests/fixtures/form8889-2026/cases.csv"
        let records = lines csv
        take 1 records `shouldBe` ["id,family,L2,L4,L9,L10,L14a,L14b,L15,excepted,L3,L5,L8,L11,L12,L13,L14c,L16,L17b"]
        length records `shouldBe` 45
        forM_ (drop 1 records) $ \row -> do
          let fields = T.splitOn "," (T.pack row)
              inputNames = ["L1", "L2", "L4", "L9", "L10", "L14a", "L14b", "L15", "Excepted"]
              -- Line 8 equals line 5 for one owner under age 55.
              targets = ["L3", "L5", "L5", "L11", "L12", "L13", "L14c", "L16", "L17b"]
              (amounts, expected) = splitAt (length inputNames) (drop 1 fields)
              inputs = Map.fromList (zip inputNames (map (read . T.unpack) amounts))
          length expected `shouldBe` length targets
          forM_ (zip targets expected) $ \(label, value) -> do
            let actual = evalGraphWithInputs graph Single inputs label
            unless (abs (actual - read (T.unpack value)) <= 1e-10) $
              expectationFailure (show (take 1 fields, label, value, actual))
