module OperationCorpusSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Ratio ((%))
import Data.Set qualified as Set
import OperationCorpusReference (Graph (..), Node (..), Op (..), checkCorpus, checkCorpusQueries, jet, rawJet)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "shared operation corpus: exact Haskell reference" $ do
  it "checks values, errors, cache, rational gradients and directional contracts" $ do
    failures <- checkCorpus "../tests/fixtures/op-corpus/v2.json"
    case failures of
      [] -> pure ()
      _ -> expectationFailure (unlines failures)
  it "checks speculative resolver traces and resource budgets" $ do
    failures <- checkCorpusQueries "../tests/fixtures/op-corpus/v2.json"
    case failures of
      [] -> pure ()
      _ -> expectationFailure (unlines failures)

  it "uses point values for reverse branch selection at a floor boundary" $ do
    let graph = Graph (Map.fromList [(0, Node "x" Input), (1, Node "floor" (Floor 0)), (2, Node "one" (Literal 1)), (3, Node "cond" (Add 1 2)), (4, Node "zero" (Literal 0)), (5, Node "out" (Conditional 3 0 4))]) [5] Map.empty
    fmap snd (rawJet graph "single" (Map.singleton "x" 0) (Map.singleton 0 (-1)) Set.empty 5) `shouldBe` Right (-1)
  it "uses true motion to select floor and quantizer bands" $ do
    let graph = Graph (Map.fromList [(0, Node "x" Input), (1, Node "q1" (Quantize 0 1 0 "floor")), (2, Node "q2" (Quantize 1 1 0 "floor")), (3, Node "floor" (Floor 1))]) [2] Map.empty
        run i = jet graph "single" (Map.singleton "x" (1 % 4)) (Map.singleton 0 (-1)) True Set.empty i
    run 2 `shouldBe` Right (0, -1)
    run 3 `shouldBe` Right (0, 0)
  it "does not adopt a planning probe against negative true condition motion" $ do
    let graph = Graph (Map.fromList [(0, Node "x" Input), (1, Node "q" (Quantize 0 1 0 "floor")), (2, Node "two" (Literal 2)), (3, Node "twice" (Mul 1 2)), (4, Node "difference" (Sub 3 0)), (5, Node "quarter" (Literal (1 % 4))), (6, Node "cond" (Add 4 5)), (7, Node "out" (Conditional 6 0 5))]) [7] Map.empty
    jet graph "single" (Map.singleton "x" (1 % 4)) (Map.singleton 0 1) True Set.empty 7 `shouldBe` Right (1 % 4, 0)
