module OperationCorpusSpec (spec) where

import OperationCorpusReference (checkCorpus)
import Test.Hspec (Spec, describe, expectationFailure, it, pendingWith)

spec :: Spec
spec = describe "shared operation corpus: exact Haskell reference" $ do
  it "checks values, errors, cache, rational gradients and directional contracts" $ do
    failures <- checkCorpus "../tests/fixtures/op-corpus/v2.json"
    case failures of
      [] -> pure ()
      _ -> expectationFailure (unlines failures)
  it "exposes the unimplemented resolver trace query" $
    pendingWith "planning-domain-error-probe: speculative_planning requires resolver_trace"
  it "exposes the unimplemented resource budget query" $
    pendingWith "planning-domain-error-probe: speculative_planning requires resource_budget"
