module OperationCorpusSpec (spec) where

import OperationCorpusReference (checkCorpus, checkCorpusQueries)
import Test.Hspec (Spec, describe, expectationFailure, it)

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
