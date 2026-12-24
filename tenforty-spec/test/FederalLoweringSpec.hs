module FederalLoweringSpec (spec) where

import Control.Monad (void)
import Data.Text (Text)
import TenForty
import TenForty.Derivation
import Test.Hspec

federalToy :: Text -> FormBuilder () -> Maybe FormError
federalToy name body =
  either Just (const Nothing) $
    form (FormId name) 2025 $ do
      void $ keyInput "L1" "amount" "An amount"
      body

spec :: Spec
spec = describe "Federal input lowering" $ do
  it "has a well-formed derivation table in every year" $
    mapM_ (\year -> derivationErrors (derivations year) `shouldBe` []) [2024, 2025, 2026]
  it "refuses a derivation cycle, an unknown concept, an object read as a value and an incomplete case" $ do
    let table = derivations 2025
        replace ident value = [if derivationId d == ident then d {derivationValue = value} else d | d <- table]
    derivationErrors (replace "ctc-qualifying-children" (QConcept "ctc-other-dependents")) `shouldSatisfy` elem "Derivation cycle"
    derivationErrors (replace "ctc-other-dependents" (QConcept "made-up")) `shouldNotBe` []
    derivationErrors (replace "ctc-other-dependents" (QConcept "federal-itemized")) `shouldNotBe` []
    derivationErrors (replace "federal.deduction-choice" (QCase DeductionElection [("Auto", 0), ("Standard", -1)])) `shouldNotBe` []
    derivationErrors (replace "eitc-qualifying-children" (QIf (CPresent "ctc-other-dependents") (QInteger 1) (QInteger 0))) `shouldNotBe` []
    derivationErrors (replace "ordinary-dividends" (QMax [QConcept "ordinary-dividends", QConcept "qualified-dividends"])) `shouldBe` []
  it "refuses presence of a Derived catalogue concept the table does not define, and normalizing an object" $ do
    derivationErrors [] `shouldBe` []
    derivationErrors [Derivation "eitc-qualifying-children" DerivedConcept "Count" (QIf (CPresent "ctc-qualifying-children") (QInteger 1) (QInteger 0))]
      `shouldNotBe` []
    derivationErrors [Derivation "eitc-qualifying-children" DerivedConcept "Count" (QIf (CPresent "federal-itemized") (QInteger 1) (QInteger 0))]
      `shouldBe` []
    derivationErrors [Derivation "federal-itemized" Normalize "Dollars" (QInteger 0)] `shouldNotBe` []
  it "accepts a binding of an input the federal form declares" $
    federalToy "us_toy" (bindsConcept pythonInput "L1" "wages") `shouldBe` Nothing
  it "refuses a binding a form does not own, of an unknown target, of the wrong unit, or on a state form" $ do
    let refused = Just (InvalidObligation "Invalid federal binding")
    federalToy "us_toy" (bindsConcept pythonInput "L9" "wages") `shouldBe` refused
    federalToy "us_toy" (bindsConcept pythonInput "L1" "made-up") `shouldBe` refused
    federalToy "us_toy" (bindsConcept pythonInput "L1" "dependent-count") `shouldBe` Nothing
    federalToy "us_toy" (bindsConcept pythonInput "L1" "federal-itemized") `shouldBe` refused
    federalToy "us_toy" (bindsDerivation pythonInput CountUnit "L1" "federal.deduction-choice") `shouldBe` refused
    federalToy "us_toy" (bindsDerivation pythonInput DollarsUnit "L1" "ctc-other-dependents") `shouldBe` refused
    federalToy "xy_toy" (bindsConcept pythonInput "L1" "wages") `shouldBe` refused
    federalToy "us_toy" (bindsConcept [Raw] "L1" "wages") `shouldBe` refused
