module Ordinary1040Spec2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty (FilingStatus (..), cgNodes)
import Test.Hspec
import US1040Core_2026 (TaxRoute (..), prepare1040)

spec :: Spec
spec = describe "2026 Form 1040 ordinary line arithmetic" $ do
  let keys = ["L9", "L10", "L12e", "L12f", "L13a", "L13b", "L17", "L19", "L20", "L23", "L24b"]
      supplied = Map.fromList [(key, 0) | key <- keys]
  it "requires an explicit ordinary route" $ do
    prepare1040 Ordinary supplied `shouldSatisfy` isRight
    forM_ [Undetermined, Preferential, OtherWorksheet] $ \route ->
      prepare1040 route supplied `shouldSatisfy` isLeft
  it "distinguishes every missing line from an explicit zero" $
    forM_ keys $ \key ->
      prepare1040 Ordinary (Map.delete key supplied) `shouldSatisfy` isLeft
  it "rejects an injected tax amount or a nonfinite input" $ do
    prepare1040 Ordinary (Map.insert "L16" 1 supplied) `shouldSatisfy` isLeft
    prepare1040 Ordinary (Map.insert "L9" (0 / 0) supplied) `shouldSatisfy` isLeft
  it "matches independent line calculations and published table rows across all statuses" $ do
    contents <- readFile "../tests/fixtures/ordinary-1040-2026/cases.csv"
    let records = lines contents
        targets = ["L11a", "L11b", "L14", "L15", "L16", "L18", "L21", "L22", "L24a", "L24c"]
    take 1 records `shouldBe` ["id,status,L9,L10,L12e,L12f,L13a,L13b,L17,L19,L20,L23,L24b,L11a,L11b,L14,L15,L16,L18,L21,L22,L24a,L24c"]
    length records `shouldBe` 56
    forM_ (drop 1 records) $ \record ->
      case T.splitOn "," (T.pack record) of
        name : code : fields -> do
          let (inputs, expected) = splitAt (length keys) fields
              status = case code of
                "single" -> Single
                "mfj" -> MarriedJoint
                "mfs" -> MarriedSeparate
                "hoh" -> HeadOfHousehold
                "qss" -> QualifyingWidow
                _ -> error (show code)
          length expected `shouldBe` length targets
          case prepare1040 Ordinary (Map.fromList (zip keys (map (read . T.unpack) inputs))) of
            Left err -> expectationFailure err
            Right (graph, values) ->
              forM_ (zip targets expected) $ \(label, wanted) -> do
                let source = if label == "L11b" then "L11a" else label
                    actual = evalGraphWithInputs graph status values source
                findNodeByName (cgNodes graph) source `shouldNotBe` Nothing
                unless (abs (actual - read (T.unpack wanted)) <= 1e-8) $
                  expectationFailure (show (name, label, wanted, actual))
        _ -> expectationFailure ("Malformed case " ++ record)
