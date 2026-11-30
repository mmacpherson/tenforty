module OperationCorpusSpec (spec) where

import OperationCorpusReference (checkCorpus)
import Test.Hspec (Spec, describe, expectationFailure, it)

spec :: Spec
spec = describe "shared operation corpus: exact Haskell reference" $ do
  it "checks every value, error and value-cache obligation" $ do
    failures <- checkCorpus "../tests/fixtures/op-corpus/v2.json"
    case failures of
      [] -> pure ()
      _ -> expectationFailure (unlines failures)
