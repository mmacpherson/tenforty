{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Main (main) where

import AllForms (allForms)
import CA540_2024
import CA540_2025
import CAFTB3506_2024
import CAFTB3506_2025
import CAFTB3514_2024
import CAFTB3514_2025
import CAScheduleCA_2024
import CAScheduleCA_2025
import Control.Exception (evaluate)
import Control.Monad (void, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft, isRight, lefts)
import Data.Foldable (forM_, for_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ratio (denominator, (%))
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector qualified as V
import EicTableSpec qualified
import ExprProperties qualified
import FederalChainsSpec2026 qualified
import FederalLoweringSpec qualified
import FederalTaxTable2026Spec qualified
import Form2441Spec2026 qualified
import Form6251Spec2026 qualified
import Form8812Spec2026 qualified
import Form8880Spec2026 qualified
import Form8959Spec2026 qualified
import HsaHouseholds2026 qualified
import HsaSpec2026 qualified
import InvestmentHouseholds2026 qualified
import JointWagesSpec2026 qualified
import OperationCorpusSpec qualified
import Ordinary1040Spec2026 qualified
import ReferenceEvaluator (evalGraph, evalGraphDetailed, evalGraphNode)
import RefundableSpec2026 qualified
import SEHouseholds2026 qualified
import SaverHouseholds2026 qualified
import ScheduleSE2026Spec qualified
import SeparateWages2026 qualified
import System.Environment (lookupEnv)
import Tables2024
import Tables2025
import TablesCA2024
import TablesCA2025
import TenForty
import TenForty.Compile.JSON qualified as JSON
import TenForty.Compile.Manifest (compileManifest)
import TenForty.Expr (Expr (Lit, PhaseOut, TaxTableQuantize), PhaseOutParameter (..), TaxTableQuantizeMode (..), extractLineRefs, extractTableRefs)
import TenForty.Table qualified as Table
import Test.Hspec
import Test.QuickCheck
import Text.Read (readMaybe)
import US1040_2024
import US1040_2025
import USForm2441_2024
import USForm2441_2025
import USForm6251_2024
import USForm6251_2025
import USForm8812_2024
import USForm8812_2025
import USForm8863_2024
import USForm8863_2025
import USForm8959_2024
import USForm8959_2025
import USForm8960_2024
import USForm8960_2025
import USForm8995_2024
import USForm8995_2025
import USSchedule1A_2025
import USSchedule1_2024
import USSchedule1_2025
import USSchedule2_2024
import USSchedule2_2025
import USSchedule3_2024
import USSchedule3_2025
import USScheduleA_2024
import USScheduleA_2025
import USScheduleB_2024
import USScheduleB_2025
import USScheduleD_2024
import USScheduleD_2025
import USScheduleEIC_2024
import USScheduleEIC_2025
import USScheduleSE_2024
import USScheduleSE_2025
import WageAdmissionSpec2026 qualified
import WageReplay2026 qualified
import WageReturnSpec2026 qualified
import YearCatalog qualified as Years

data TaxYear = TaxYear
  { tyYear :: Int,
    tyBrackets :: NonEmpty Bracket,
    tyStdDed :: ByStatus (Amount Dollars),
    tyForm :: Either FormError Form
  }

taxYears :: [TaxYear]
taxYears =
  [ TaxYear 2024 federalBrackets2024 standardDeduction2024 us1040_2024,
    TaxYear 2025 federalBrackets2025 standardDeduction2025 us1040_2025
  ]

data CATaxYear = CATaxYear
  { caYear :: Int,
    caBrackets :: NonEmpty Bracket,
    _caStdDed :: ByStatus (Amount Dollars),
    caForm :: Either FormError Form
  }

caTaxYears :: [CATaxYear]
caTaxYears =
  [ CATaxYear 2024 californiaBrackets2024 caStandardDeduction2024 ca540_2024,
    CATaxYear 2025 californiaBrackets2025 caStandardDeduction2025 ca540_2025
  ]

evalBracketRateAt :: Table -> FilingStatus -> Rational -> Double
evalBracketRateAt table status income =
  case form "rate_probe" 2025 (void (compute "result" "Result" "Result" Interior (dollars 1 .*. bracketRateAt table (dollars income)))) of
    Left err -> error ("evalBracketRateAt: " ++ show err)
    Right frm -> evalGraphNode (compileForm frm) status 0 "result"

getExampleCount :: IO Int
getExampleCount = do
  env <- lookupEnv "QUICKCHECK_EXAMPLES"
  pure $ fromMaybe 1000 (env >>= readMaybe)

main :: IO ()
main = do
  n <- getExampleCount
  hspec $ parallel $ spec n

spec :: Int -> Spec
spec n = do
  describe "Year catalog" $ do
    it "rejects unknown, empty, broken, duplicate and misdated form sets" $ do
      isLeft (Years.selectYear "2099") `shouldBe` True
      let validate = Years.validateYear . Years.YearSet 2026 Years.Released
          filename = "us_test_2026.json"
          valid = (filename, form "us_test" 2026 $ void $ keyOutput "X" "test" "Test" (dollars 1))
          broken = (filename, form "us_test" 2026 $ outputs ["Missing"])
          missing = (filename, form "us_test" 2026 $ void $ keyOutput "X" "test" "Test" (importForm (lineRef "us_other" "X" :: LineRef Dollars)))
      validate [valid] `shouldSatisfy` isRight
      mapM_ (\entries -> validate entries `shouldSatisfy` isLeft) [[], [broken], [valid, valid], [missing], [("other.json", snd valid)], [(filename, form "us_test" 2025 (pure ()))]]
    it "checks development lookup names, line roles and the link between them" $ do
      let lookupForm connected extra = form "us_probe" 2026 $ do
            income <- keyInput "In" "income" "Income"
            when extra $ void $ keyInput "Other" "other" "Other"
            void $ keyOutput "Out" "result" "Result" (if connected then income .+. dollars 1 else dollars 1)
            outputs ["Out"]
          check frm owner source result =
            Years.validateYear (Years.YearSet 2026 (Years.Development (Years.OrdinaryTaxLookup owner source result)) [("us_probe_2026.json", frm)])
          probe = check (lookupForm True False)
      probe "us_probe" "In" "Out" `shouldSatisfy` isRight
      mapM_
        (`shouldSatisfy` isLeft)
        [ probe "other" "In" "Out",
          probe "us_probe" "Bad" "Out",
          probe "us_probe" "In" "Bad",
          probe "us_probe" "Out" "In",
          check (lookupForm True True) "us_probe" "In" "Out",
          check (lookupForm False False) "us_probe" "In" "Out"
        ]
    it "rejects undeclared wage inputs and a missing line 24a" $ do
      entry <- either fail pure (Years.selectYear "2026")
      let extra = ("extra_2026.json", form "extra" 2026 $ void $ keyInput "X" "extra" "Extra")
          omitTotal frm = frm {formOutputIds = Set.delete "L24a" (formOutputIds frm)}
          check entries = Years.validateYear entry {Years.entries = entries}
      check (extra : Years.entries entry) `shouldSatisfy` isLeft
      check [(file, fmap omitTotal frm) | (file, frm) <- Years.entries entry] `shouldSatisfy` isLeft
    it "rejects a wrong W-2 owner or box even when input IDs still match" $ do
      entry <- either fail pure (Years.selectYear "2026")
      let change owner lid edit frm
            | formId frm == owner = frm {formLineMap = Map.adjust edit lid (formLineMap frm)}
            | otherwise = frm
          check edit = Years.validateYear entry {Years.entries = [(file, fmap edit frm) | (file, frm) <- Years.entries entry]}
      check (change "wages" "First" (\ln -> ln {lineName = "spouse"})) `shouldSatisfy` isLeft
      check (change "wages" "Medicare" (\ln -> ln {lineType = LineComputed (dollars 0)})) `shouldSatisfy` isLeft
      check (change "us_schedule_se" "L8a" (\ln -> ln {lineName = "w2_medicare_wages"})) `shouldSatisfy` isLeft
      check (change "us_schedule_se" "L9" (\ln -> ln {lineType = LineComputed (dollars 0)})) `shouldSatisfy` isLeft
    it "validates each year and keeps allForms released-only" $ do
      sets <- either fail pure Years.releasedSets
      mapM_ (either fail (const (pure ())) . Years.validateYear) Years.catalog
      sort (map fst (concatMap Years.entries sets)) `shouldBe` sort (map fst allForms)
  EicTableSpec.spec
  RefundableSpec2026.spec
  FederalLoweringSpec.spec
  ExprProperties.spec
  FederalChainsSpec2026.spec
  FederalTaxTable2026Spec.spec
  Form2441Spec2026.spec
  Form6251Spec2026.spec
  Form8812Spec2026.spec
  Form8880Spec2026.spec
  Form8959Spec2026.spec
  HsaSpec2026.spec
  InvestmentHouseholds2026.spec
  SeparateWages2026.spec
  JointWagesSpec2026.spec
  OperationCorpusSpec.spec
  Ordinary1040Spec2026.spec
  WageReplay2026.spec
  WageReturnSpec2026.spec
  WageAdmissionSpec2026.spec

  describe "Form obligations" $ do
    it "emits each declaration and reports only outputs reached by a stub" $ do
      let toy = form "xy_toy" 2025 $ do
            wages <- fact DollarsUnit "Wages" "wages" "wages" "Taxable wages"
            let agePolicies = [(Single, SilentBaseline False "Toy instructions p. 1" "Special age exemption")]
            youth <- stateFact BoolUnit "Young" "young" "Age eligibility" agePolicies False "Toy instructions p. 1"
            prepared <- rawFact DollarsUnit "Prepared" "prepared" "Prepared amount"
            gap <- stub "Missing" "missing" "tenforty-toy" "Missing special computation"
            void $ keyOutput "Computed" "computed" "Affected output" (wages .+. gap .+. ifTrue (present "Young") (ifTrue youth prepared (dollars 0)) (dollars 0))
            void $ keyOutput "Separate" "separate" "Unaffected output" wages
            publicOutput "state_total_tax" "Computed"
            publicOutput "state_taxable_income" "Separate"
            rejects "toy_rejects" ["ordinary-dividends"] "Use a prepared amount"
            ignoredByLaw "rental-income" "Toy law p. 1" ["Computed"]
            planningNeedsOwner "toy_owner" [Single] ["wages"] "An owner is required"
            requireThat (Require "toy_invariant" [Single] [] ["Young"] [LessEqual (IntegerLiteral 0) (IntegerLiteral 1)] "Bound failed")
      case toy of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let encoded = BL.toStrict (Aeson.encode (compileManifest 2025 "test-hash" [frm]))
          encoded `shouldSatisfy` (\bytes -> all (`BS.isInfixOf` bytes) ["silent_baseline", "toy_invariant", "toy_owner", "toy_rejects", "test-hash", "\"outputs\":[\"state_total_tax\"]"])
          let graph = compileForm frm
              graphJson = BL.toStrict (Aeson.encode (resolveForms [graph]))
              inputNames = [nodeName (cgNodes graph Map.! key) | key <- cgInputs graph]
          inputNames `shouldNotContain` [Just "Missing"]
          graphJson `shouldSatisfy` (\bytes -> all (`BS.isInfixOf` bytes) ["\"type\":\"fact\"", "\"type\":\"present\"", "\"type\":\"unimplemented\"", "\"type\":\"require\""])

    it "rejects an uncatalogued binding" $ do
      let toy = form "xy_toy" 2025 $ do
            amount <- fact DollarsUnit "Amount" "amount" "unknown" "Uncatalogued input"
            void (keyOutput "Computed" "computed" "Output" amount)
            publicOutput "state_total_tax" "Computed"
      toy `shouldSatisfy` isLeft
    it "rejects a bound stub" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ fact DollarsUnit "Amount" "amount" "wages" "Input"
            value <- stub "Amount" "amount" "tenforty-toy" "Missing"
            void $ keyOutput "Computed" "computed" "Output" value
            publicOutput "state_total_tax" "Computed"
      toy `shouldSatisfy` isLeft
    it "rejects a silent baseline without a documented reason" $ do
      let toy =
            form "xy_toy" 2025 $
              void $
                stateFact BoolUnit "Choice" "choice" "Eligibility" [(Single, SilentBaseline False "Toy citation" "")] False ""
      toy `shouldSatisfy` isLeft
    it "accepts raw supply for a required fact and refuses a fact with no supply surface" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ rawFactWithPolicies DollarsUnit "Amount" "amount" [(Single, Required)] "Prepared amount"
      case toy of
        Left err -> expectationFailure (show err)
        Right frm -> case formObligations frm of
          [DeclaredFact declared] ->
            validateForm frm {formObligations = [DeclaredFact declared {factSupply = []}]}
              `shouldBe` [InvalidObligation "Invalid fact declaration"]
          obligations -> expectationFailure (show obligations)
    it "rejects unsupported units on raw and state fact declarations" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ rawFact DollarsUnit "Amount" "amount" "Prepared amount"
      case toy of
        Left err -> expectationFailure (show err)
        Right frm -> case formObligations frm of
          [DeclaredFact declared] ->
            forM_ [RawFact, StateFact "prepared_amount"] $ \kind ->
              validateForm frm {formObligations = [DeclaredFact declared {factKind = kind, factUnit = "Bogus"}]}
                `shouldBe` [InvalidObligation "Invalid fact declaration"]
          obligations -> expectationFailure (show obligations)
    it "rejects a conditional requirement with an unknown identifier" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ stateFact DollarsUnit "Amount" "amount" "Prepared amount" [(Single, ZeroIfAbsent)] False ""
            declare (RequiredWhen "amount" "unknown" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Prepared amount needed")
      lefts [toy] `shouldBe` [InvalidObligation "Invalid conditional fact requirement"]
    it "accepts a line-conditional requirement only on a declared status and line" $ do
      let toy statuses lid = form "xy_toy" 2025 $ do
            amount <- stateFact DollarsUnit "Amount" "amount" "Prepared amount" [(MarriedSeparate, ZeroIfAbsent)] False ""
            _ <- interior "Needed" "needed" (ifGte (dollars 100) amount (dollars 1) (dollars 0))
            declare (RequiredWhenLine "amount" "state.xy_amount" statuses lid "Prepared amount needed")
      lefts [toy [MarriedSeparate] "Needed"] `shouldBe` []
      lefts [toy [Single] "Needed"] `shouldBe` [InvalidObligation "Invalid line-conditional fact requirement"]
      lefts [toy [MarriedSeparate] "Missing"] `shouldBe` [InvalidObligation "Invalid line-conditional fact requirement"]
    it "accepts a fact presence line only when it is a raw Bool fact" $ do
      let toy unit = form "xy_toy" 2025 $ do
            void $ stateFact DollarsUnit "Amount" "amount" "Prepared amount" [(Single, ZeroIfAbsent)] False ""
            void $ rawFactWithPolicies unit "Given" "given" [(Single, ZeroIfAbsent)] "Amount supplied"
            declare (FactPresence "amount" "Given")
      lefts [toy BoolUnit] `shouldBe` []
      lefts [toy DollarsUnit] `shouldBe` [InvalidObligation "Invalid fact presence declaration"]
    it "accepts a reported assumption only over request concepts and its own state facts" $ do
      let invalid = [InvalidObligation "Invalid reported assumption"]
          toy path value condition = form "xy_toy" 2025 $ do
            void $ stateFact DollarsUnit "Amount" "amount" "Prepared amount" [(Single, ZeroIfAbsent)] False ""
            reportedWhen "xy.toy.amount" path value condition "Amount taken as 0."
          absent = ReportNot (ReportStatePresent "amount")
      lefts [toy "state_facts.XY.amount" (ReportInteger 0) (ReportAll [ReportNonzero "wages", absent])] `shouldBe` []
      lefts [toy "" (ReportText "not_included") ReportAlways] `shouldBe` []
      lefts [toy "" (ReportText "taken") (ReportAny [ReportPresent "ctc-dependent-count", absent])] `shouldBe` []
      lefts [toy "state_facts.ZZ.amount" (ReportInteger 0) absent] `shouldBe` invalid
      lefts [toy "state_facts.XY.other" (ReportInteger 0) absent] `shouldBe` invalid
      lefts [toy "" (ReportText " ") absent] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportAll [])] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportAny [])] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportNonzero "salary")] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportPresent "ctc-qualifying-children")] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportNot (ReportStatePresent "other"))] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportStateTrue "amount")] `shouldBe` invalid
    it "rejects a reported assumption id declared twice across reporting families" $ do
      let toy = form "xy_toy" 2025 $ do
            amount <- stateFact DollarsUnit "Amount" "amount" "Prepared amount" [(Single, ZeroIfAbsent)] False ""
            void $ keyOutput "Computed" "computed" "Output" amount
            publicOutput "state_total_tax" "Computed"
            reportedWhenLine "xy.toy.amount" "" "Computed" False "Line reading."
            reportedWhen "xy.toy.amount" "" (ReportText "taken") ReportAlways "Request reading."
      lefts [toy] `shouldBe` [InvalidObligation "Duplicate reported assumption id"]
    it "accepts a federal reported assumption only over request concepts and public fields" $ do
      let invalid = [InvalidObligation "Invalid reported assumption"]
          toy path value condition = form "us_toy" 2025 $ reportedWhen "us.toy" path value condition "Federal reading."
          omitted = ReportNot (ReportPresent "ctc-dependent-count")
      lefts [toy "" (ReportText "w2_box_1") (ReportPositive "wages")] `shouldBe` []
      lefts [toy "num_ctc_dependents" (ReportText "all") (ReportAll [ReportPositive "dependent-count", omitted])] `shouldBe` []
      lefts [toy "state_facts.US.num_ctc_dependents" (ReportText "all") omitted] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportNot (ReportStatePresent "state_wages"))] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportPositive "ctc-qualifying-children")] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportPositive "filer-blind")] `shouldBe` invalid
      lefts [toy "" (ReportText "taken") (ReportNonzero "filer-blind")] `shouldBe` []
      let stateToy = form "xy_toy" 2025 $ reportedWhen "xy.toy" "" (ReportText "taken") (ReportAny [ReportPositive "filer-blind"]) "State reading."
      lefts [stateToy] `shouldBe` invalid
      lefts [toy "" (ReportInteger (2 ^ (53 :: Int))) ReportAlways] `shouldBe` invalid
      lefts [toy "" (ReportInteger (2 ^ (53 :: Int) - 1)) ReportAlways] `shouldBe` []
    it "accepts an input invariant only on a federal form over supplied counts" $ do
      let invalid = [InvalidObligation "Invalid input invariant"]
          bound present left right =
            InputRequire "toy-bound" allFilingStatuses present [InputLessEqual left right] "Toy bound."
          toy name req = form name 2025 $ requireInputs req
          shipped = bound ["ctc-dependent-count"] "ctc-dependent-count" "dependent-count"
      lefts [toy "us_toy" shipped] `shouldBe` []
      lefts [toy "xy_toy" shipped] `shouldBe` invalid
      lefts [toy "us_toy" (bound [] "ctc-dependent-count" "wages")] `shouldBe` invalid
      lefts [toy "us_toy" (bound [] "ctc-qualifying-children" "dependent-count")] `shouldBe` invalid
      lefts [toy "us_toy" (bound ["wages"] "ctc-dependent-count" "dependent-count")] `shouldBe` invalid
      lefts [toy "us_toy" shipped {inputRequireStatuses = []}] `shouldBe` invalid
      lefts [toy "us_toy" shipped {inputRequirePredicates = []}] `shouldBe` invalid
    it "rejects repeated state fact names" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ stateFact DollarsUnit "First" "amount" "First fact" [(Single, Required)] True ""
            void $ stateFact BoolUnit "Second" "amount" "Second fact" [(Single, Required)] False ""
      lefts [toy] `shouldBe` [InvalidObligation "Duplicate state fact field"]
    it "rejects repeated public output names" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ keyOutput "First" "first" "First output" (dollars 0)
            void $ keyOutput "Second" "second" "Second output" (dollars 0)
            publicOutput "state_total_tax" "First"
            publicOutput "state_total_tax" "Second"
      lefts [toy] `shouldBe` [InvalidObligation "Duplicate public output field"]
    it "rejects repeated bindings for one concept" $ do
      let toy = form "xy_toy" 2025 $ do
            first <- fact DollarsUnit "First" "first" "wages" "First wages"
            second <- fact DollarsUnit "Second" "second" "wages" "Second wages"
            void $ keyOutput "Computed" "computed" "Output" (first .+. second)
            publicOutput "state_total_tax" "Computed"
      lefts [toy] `shouldBe` [InvalidObligation "Duplicate concept binding"]
    it "rejects a predicate reading an unrounded dollar input" $ do
      let toy = form "xy_toy" 2025 $ do
            void $ rawFact DollarsUnit "Amount" "amount" "An unrounded amount"
            requireThat (Require "toy_invariant" [Single] [] [] [Less (IntegerLine "Amount") (IntegerLiteral 1)] "Bound failed")
      toy `shouldSatisfy` isLeft

  describe "FilingStatus" $ do
    it "has exactly 5 values" $
      length allFilingStatuses `shouldBe` 5

    it "byStatus covers all statuses" $
      let bs = byStatus 1 2 3 4 5 :: ByStatus Int
       in map (forStatus bs) allFilingStatuses `shouldBe` [1, 2, 3, 4, 5]

  describe "Amount" $ do
    it "addition is commutative" $ property $ \(a :: Rational) (b :: Rational) ->
      Amount a + Amount b == (Amount b + Amount a :: Amount Dollars)

    it "multiplication by rate scales correctly" $ property $ \(d :: Rational) (r :: Rational) ->
      unAmount (Amount d * Amount r :: Amount Dollars) == d * r

  describe "Form 6251 MFS line-4 tables" $ do
    it "derives the 2024 threshold and cap from the exemption table" $ do
      amtMfsIncreaseThreshold2024 `shouldBe` 875950
      amtMfsIncreaseCap2024 `shouldBe` 66650

    it "derives the 2025 threshold and cap from the exemption table" $ do
      amtMfsIncreaseThreshold2025 `shouldBe` 900350
      amtMfsIncreaseCap2025 `shouldBe` 68500

  describe "preferential-rate tables" $ do
    it "uses the current 2024 MFS boundaries" $ do
      forStatus qualifiedDividend0PctMax2024 MarriedSeparate `shouldBe` 47025
      forStatus qualifiedDividend15PctMax2024 MarriedSeparate `shouldBe` 291850

    it "uses the current 2025 MFS boundaries" $ do
      forStatus qualifiedDividend0PctMax2025 MarriedSeparate `shouldBe` 48350
      forStatus qualifiedDividend15PctMax2025 MarriedSeparate `shouldBe` 300000

  describe "BracketTable" $ do
    forM_ taxYears $ \ty -> do
      let yr = show (tyYear ty)

      it ("validates federal brackets " ++ yr) $
        case mkBracketTable (tyBrackets ty) of
          Right _ -> pure ()
          Left err -> expectationFailure err

      it ("bracket tax is non-negative (" ++ yr ++ ")") $ property $ \(Positive inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (tyBrackets ty) of
            Right bt -> evalBracketTax bt status (Amount inc) >= 0
            Left _ -> False

      it ("bracket tax is monotonic in income (" ++ yr ++ ")") $ property $ \(Positive base) (Positive extra) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (tyBrackets ty) of
            Right bt ->
              let tax1 = evalBracketTax bt status (Amount base)
                  tax2 = evalBracketTax bt status (Amount (base + extra))
               in tax2 >= tax1
            Left _ -> False

      it ("bracket tax is less than income (" ++ yr ++ ")") $ property $ \(Positive inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (tyBrackets ty) of
            Right bt ->
              let tax = evalBracketTax bt status (Amount inc)
               in tax <= Amount inc
            Left _ -> False

      it ("marginal rate is bounded 0-37% (" ++ yr ++ ")") $ property $ \(Positive inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (tyBrackets ty) of
            Right bt ->
              let r = marginalRate bt status (Amount inc)
               in r >= 0 && r <= 0.37
            Left _ -> False

      it ("bracketRateAt agrees with marginalRate (" ++ yr ++ ")") $ property $ \(NonNegative inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (tyBrackets ty) of
            Right bt ->
              evalBracketRateAt (TableBracket "rate_probe" bt) status inc
                === fromRational (unAmount (marginalRate bt status (Amount inc)))
            Left _ -> property False

      it ("bracketRateAt puts an exact breakpoint in the lower bracket (" ++ yr ++ ")") $
        forM_ allFilingStatuses $ \status ->
          case mkBracketTable (tyBrackets ty) of
            Right bt ->
              forM_ (zip (bracketTableList bt) (drop 1 (bracketTableList bt))) $ \(lower, upper) ->
                for_ (bracketThreshold lower) $ \thresholds -> do
                  let threshold = unAmount (forStatus thresholds status)
                      probe = evalBracketRateAt (TableBracket "rate_probe" bt) status
                  probe threshold `shouldBe` fromRational (unAmount (bracketRate lower))
                  probe (threshold + 1) `shouldBe` fromRational (unAmount (bracketRate upper))
            Left err -> expectationFailure err

  describe "California BracketTable" $ do
    forM_ caTaxYears $ \cty -> do
      let yr = show (caYear cty)

      it ("validates California brackets " ++ yr) $
        case mkBracketTable (caBrackets cty) of
          Right _ -> pure ()
          Left err -> expectationFailure err

      it ("CA bracket tax is non-negative (" ++ yr ++ ")") $ property $ \(Positive inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (caBrackets cty) of
            Right bt -> evalBracketTax bt status (Amount inc) >= 0
            Left _ -> False

      it ("CA bracket tax is monotonic in income (" ++ yr ++ ")") $ property $ \(Positive base) (Positive extra) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (caBrackets cty) of
            Right bt ->
              let tax1 = evalBracketTax bt status (Amount base)
                  tax2 = evalBracketTax bt status (Amount (base + extra))
               in tax2 >= tax1
            Left _ -> False

      it ("CA bracket tax is less than income (" ++ yr ++ ")") $ property $ \(Positive inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (caBrackets cty) of
            Right bt ->
              let tax = evalBracketTax bt status (Amount inc)
               in tax <= Amount inc
            Left _ -> False

      it ("CA marginal rate is bounded 0-12.3% (" ++ yr ++ ")") $ property $ \(Positive inc) ->
        forAll (elements allFilingStatuses) $ \status ->
          case mkBracketTable (caBrackets cty) of
            Right bt ->
              let r = marginalRate bt status (Amount inc)
               in r >= 0 && r <= 0.123
            Left _ -> False

  describe "PhaseOut" $ do
    let ctc = childTaxCredit2025

    it "phase-out decreases as AGI increases past threshold" $ property $ \(Positive excess) ->
      forAll (elements allFilingStatuses) $ \status ->
        let threshold = unAmount (forStatus (poThreshold ctc) status)
            credit1 = evalPhaseOut ctc status (Amount threshold)
            credit2 = evalPhaseOut ctc status (Amount (threshold + excess))
         in credit2 <= credit1

    it "phase-out never exceeds base" $ property $ \(Positive agi) ->
      forAll (elements allFilingStatuses) $ \status ->
        evalPhaseOut ctc status (Amount agi) <= poBase ctc

    it "phase-out is non-negative" $ property $ \(Positive agi) ->
      forAll (elements allFilingStatuses) $ \status ->
        evalPhaseOut ctc status (Amount agi) >= 0

  describe "Form Validation" $ do
    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " is valid") $
        case tyForm ty of
          Right _ -> pure ()
          Left err -> expectationFailure $ show err

    it "detects unresolved cross-form imports in a form set" $ do
      let fid = FormId . T.pack
          lid = LineId . T.pack
      case form (fid "target") 2024 (void (input (lid "L1") "Target Line" "" Interior)) of
        Left err -> expectationFailure $ show err
        Right targetForm ->
          case form
            (fid "source")
            2024
            (void (compute (lid "L2") "Source Line" "" Interior (importLine (fid "target") (lid "L9")))) of
            Left err -> expectationFailure $ show err
            Right sourceForm -> do
              let errors = validateFormSet [sourceForm, targetForm]
              errors
                `shouldBe` [ UnresolvedImport
                               { fsErrorYear = 2024,
                                 fsErrorSourceForm = fid "source",
                                 fsErrorSourceLine = lid "L2",
                                 fsErrorTargetForm = fid "target",
                                 fsErrorTargetLine = lid "L9"
                               }
                           ]

    it "US Schedule 1 2024 is valid" $
      case usSchedule1_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule 1 2025 is valid" $
      case usSchedule1_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule 1-A 2025 is valid" $
      case usSchedule1A_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US 1040 2025 imports Schedule 1-A line 38 for line 13b" $
      case us1040_2025 of
        Right frm ->
          cgImports (compileForm frm) `shouldContain` [("us_schedule_1a", "L38", 2025)]
        Left err -> expectationFailure $ show err

    it "US Form 6251 2025 adds back only the Schedule 1-A senior deduction" $
      case usForm6251_2025 of
        Right frm -> do
          let imports = cgImports (compileForm frm)
          imports `shouldContain` [("us_schedule_1a", "L37", 2025)]
          imports `shouldNotContain` [("us_schedule_1a", "L38", 2025)]
        Left err -> expectationFailure $ show err

    it "US Schedule 2 2024 is valid" $
      case usSchedule2_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule 2 2025 is valid" $
      case usSchedule2_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule 3 2024 is valid" $
      case usSchedule3_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule 3 2025 is valid" $
      case usSchedule3_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule A 2024 is valid" $
      case usScheduleA_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule A 2025 is valid" $
      case usScheduleA_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule D 2024 is valid" $
      case usScheduleD_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule D 2025 is valid" $
      case usScheduleD_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule B 2024 is valid" $
      case usScheduleB_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule B 2025 is valid" $
      case usScheduleB_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule SE 2024 is valid" $
      case usScheduleSE_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule SE 2025 is valid" $
      case usScheduleSE_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule EIC 2024 is valid" $
      case usScheduleEIC_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Schedule EIC 2025 is valid" $
      case usScheduleEIC_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 2441 2024 is valid" $
      case usForm2441_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 2441 2025 is valid" $
      case usForm2441_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 6251 2024 is valid" $
      case usForm6251_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 6251 2025 is valid" $
      case usForm6251_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8812 2024 is valid" $
      case usForm8812_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8812 2025 is valid" $
      case usForm8812_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8863 2024 is valid" $
      case usForm8863_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8863 2025 is valid" $
      case usForm8863_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8959 2024 is valid" $
      case usForm8959_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8959 2025 is valid" $
      case usForm8959_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8960 2024 is valid" $
      case usForm8960_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "US Form 8960 2025 is valid" $
      case usForm8960_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    forM_ caTaxYears $ \cty ->
      it ("CA 540 " ++ show (caYear cty) ++ " is valid") $
        case caForm cty of
          Right _ -> pure ()
          Left err -> expectationFailure $ show err

    it "CA Schedule CA 2024 is valid" $
      case caScheduleCA_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "CA Schedule CA 2025 is valid" $
      case caScheduleCA_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "CA FTB 3506 2024 is valid" $
      case caFTB3506_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "CA FTB 3506 2025 is valid" $
      case caFTB3506_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "CA FTB 3514 2024 is valid" $
      case caFTB3514_2024 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

    it "CA FTB 3514 2025 is valid" $
      case caFTB3514_2025 of
        Right _ -> pure ()
        Left err -> expectationFailure $ show err

  describe "TableLookup rejection (tenforty-tj2.7)" $ do
    let probeTable = TableId "probe_table"
        income = LineId "L1"
        tax = LineId "L2"
        probeBrackets = either error id (mkBracketTable federalBrackets2024)
        probeEntries =
          either error id $
            mkLookupTable (LookupEntry 0 1000 (byStatus 1 1 1 1 1) :| [])
        lookupForm = do
          defineTable (TableBracket probeTable probeBrackets)
          incomeRef <- input income "Income" "" Interior
          void (compute tax "Tax" "" Interior (tableLookup probeTable incomeRef))
          outputs [tax]

    it "rejects a line that uses tableLookup" $
      (formId <$> form (FormId "probe") 2024 lookupForm)
        `shouldBe` Left (UnsupportedTableLookup tax probeTable)

    it "rejects a defined lookup table" $ do
      let definesLookupTable = do
            defineTable (Table.TableLookup probeTable probeEntries)
            void (input income "Income" "" Interior)
      (formId <$> form (FormId "probe") 2024 definesLookupTable)
        `shouldBe` Left (UnsupportedLookupTable probeTable)

    let unvalidatedWith taxExpr =
          Form
            { formId = FormId "probe",
              formYear = 2024,
              formLineMap =
                Map.fromList
                  [ (income, Line income "Income" "" Interior LineInput),
                    (tax, Line tax "Tax" "" Interior (LineComputed taxExpr))
                  ],
              formLineOrder = [income, tax],
              formOutputIds = Set.singleton tax,
              formTableMap = Map.singleton probeTable (TableBracket probeTable probeBrackets)
            }
        compileRejection =
          errorCall "TableLookup is not supported by the graph compiler (tenforty-tj2.7): probe -> probe_table"

    it "compileForm rejects a TableLookup that bypassed validation" $
      evaluate (BL.length (compileFormToJSON (unvalidatedWith (tableLookup probeTable (line income)))))
        `shouldThrow` compileRejection

    it "compileForm rejects a TableLookup hidden in a PhaseOut constant" $ do
      let hiddenInPhaseOut =
            PhaseOut (tableLookup probeTable (line income)) (dollars 0) (rate 0.1) (line income)
      evaluate (BL.length (compileFormToJSON (unvalidatedWith hiddenInPhaseOut)))
        `shouldThrow` compileRejection

  describe "PhaseOut parameter rejection (tenforty-tj2.16)" $ do
    let income = LineId "L1a"
        credit = LineId "L2"
        validThresholds = byStatusE (byStatus (dollars 100) (dollars 200) (dollars 300) (dollars 400) (dollars 500))
        literalPhaseOut = PhaseOut (dollars 1000) validThresholds (rate 0.1) (line income)
        invalidParameters =
          [ ("negative base", PhaseOutBase, PhaseOut (dollars (-0.5)) (dollars 100) (rate 0.1) (line income)),
            ("computed base", PhaseOutBase, PhaseOut (dollars 500 .+. dollars 500) (dollars 100) (rate 0.1) (line income)),
            ("line base", PhaseOutBase, PhaseOut (line income) (dollars 100) (rate 0.1) (line income)),
            ("imported base", PhaseOutBase, PhaseOut (importLine (FormId "source") income) (dollars 100) (rate 0.1) (line income)),
            ("status-dependent base", PhaseOutBase, PhaseOut validThresholds (dollars 100) (rate 0.1) (line income)),
            ("computed threshold", PhaseOutThreshold, PhaseOut (dollars 1000) (dollars 50 .+. dollars 50) (rate 0.1) (line income)),
            ("line threshold", PhaseOutThreshold, PhaseOut (dollars 1000) (line income) (rate 0.1) (line income)),
            ("computed rate", PhaseOutRate, PhaseOut (dollars 1000) (dollars 100) (rate 0.05 .+. rate 0.05) (line income)),
            ("status-dependent rate", PhaseOutRate, PhaseOut (dollars 1000) (dollars 100) (byStatusE (byStatus (rate 0.1) (rate 0.2) (rate 0.3) (rate 0.4) (rate 0.5))) (line income))
          ]
            <> [ ("computed threshold for " <> show status, PhaseOutThreshold, PhaseOut (dollars 1000) (byStatusE thresholds) (rate 0.1) (line income))
               | status <- [Single, MarriedJoint, MarriedSeparate, HeadOfHousehold, QualifyingWidow],
                 let threshold selected = if selected == status then dollars 50 .+. dollars 50 else dollars 100
                     thresholds = byStatus (threshold Single) (threshold MarriedJoint) (threshold MarriedSeparate) (threshold HeadOfHousehold) (threshold QualifyingWidow)
               ]
        probeForm expression = form (FormId "phaseout_probe") 2024 $ do
          void (input income "Income" "" Interior)
          void (compute credit "Credit" "" Interior expression)
          outputs [credit]
        unvalidated expression =
          Form
            { formId = FormId "phaseout_probe",
              formYear = 2024,
              formLineMap = Map.fromList [(income, Line income "Income" "" Interior LineInput), (credit, Line credit "Credit" "" Interior (LineComputed expression))],
              formLineOrder = [income, credit],
              formOutputIds = Set.singleton credit,
              formTableMap = Map.empty,
              formObligations = []
            }

    forM_ invalidParameters $ \(name, parameter, expression) -> do
      it ("rejects " <> name <> " during form validation") $
        (formId <$> probeForm expression) `shouldBe` Left (UnsupportedPhaseOutParameter credit parameter)
      it ("rejects " <> name <> " when validation is bypassed") $
        evaluate (BL.length (compileFormToJSON (unvalidated expression)))
          `shouldThrow` errorCall ("Unsupported PhaseOut parameter in the graph compiler (tenforty-tj2.16): phaseout_probe -> L2 -> " <> show parameter)

    it "rejects a nested phase-out in an inactive branch" $
      (formId <$> probeForm (ifPos (dollars 1) literalPhaseOut (dollars 0 .+. PhaseOut (line income) (dollars 100) (rate 0.1) (line income))))
        `shouldBe` Left (UnsupportedPhaseOutParameter credit PhaseOutBase)

    forM_ [TableFloor, TableRound] $ \mode -> do
      let nestedPhaseOut = TaxTableQuantize mode 50 25 (PhaseOut (line income) (dollars 100) (rate 0.1) (line income))
      it ("rejects a non-literal phase-out inside " <> show mode <> " during validation") $
        (formId <$> probeForm nestedPhaseOut) `shouldBe` Left (UnsupportedPhaseOutParameter credit PhaseOutBase)
      it ("rejects a non-literal phase-out inside " <> show mode <> " when validation is bypassed") $
        evaluate (BL.length (compileFormToJSON (unvalidated nestedPhaseOut)))
          `shouldThrow` errorCall "Unsupported PhaseOut parameter in the graph compiler (tenforty-tj2.16): phaseout_probe -> L2 -> PhaseOutBase"

    it "rejects an invalid worksheet step" $
      ( formId
          <$> form
            (FormId "phaseout_probe")
            2024
            ( do
                void (input income "Income" "" Interior)
                void (worksheet credit "Credit" "" Interior [(LineId "W1", "Phase-out", PhaseOut (dollars 1000) (line income) (rate 0.1) (line income))])
                outputs [credit]
            )
      )
        `shouldBe` Left (UnsupportedPhaseOutParameter credit PhaseOutThreshold)

    it "rejects a negative literal PhaseOut base even in an inactive branch" $ do
      let negativeBase = PhaseOut (dollars (-0.5)) (dollars 4) (rate 0.5) (line income)
      (formId <$> probeForm (ifPos (dollars 1) literalPhaseOut negativeBase))
        `shouldBe` Left (UnsupportedPhaseOutParameter credit PhaseOutBase)
      evaluate (BL.length (compileFormToJSON (unvalidated (ifPos (dollars 1) literalPhaseOut negativeBase))))
        `shouldThrow` errorCall "Unsupported PhaseOut parameter in the graph compiler (tenforty-tj2.16): phaseout_probe -> L2 -> PhaseOutBase"

    forM_ [(0, 0.5, [0, 0, 0]), (0, -0.5, [0, 0, 0.5]), (2, 0.5, [2, 2, 1.5])] $ \(base, slope, expected) ->
      it ("compiles PhaseOut around the threshold with base and rate " <> show (base, slope)) $
        case probeForm (PhaseOut (dollars base) (dollars 4) (rate slope) (line income)) of
          Left err -> expectationFailure (show err)
          Right frm ->
            map (\agi -> evalGraphNode (compileForm frm) Single agi "L2_Credit") [3, 4, 5]
              `shouldBe` expected

    it "preserves literal and status-literal parameters for all statuses" $
      case probeForm literalPhaseOut of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let graph = compileForm frm
          forM_ [(Single, 950), (MarriedJoint, 960), (MarriedSeparate, 970), (HeadOfHousehold, 980), (QualifyingWidow, 990)] $ \(status, expected) ->
            evalGraphNode graph status 600 "L2_Credit" `shouldBe` expected

    it "preserves a shared literal threshold and a computed AGI" $
      case probeForm (PhaseOut (dollars 1000) (dollars 100) (rate 0.1) (line income .+. dollars 100)) of
        Left err -> expectationFailure (show err)
        Right frm -> evalGraphNode (compileForm frm) Single 500 "L2_Credit" `shouldBe` 950

  describe "Tax-table quantization foundation (tenforty-xew)" $ do
    let tableId = TableId "probe_rates"
        Right table = mkTaxTable 50 (Amount 25) tableId
        toyForm = form (FormId "table_probe") 2024 $ do
          defineTable (Table.TableBracket tableId (Table.BracketTable (Table.TopBracket (Amount 0.1) :| [])))
          income <- input (LineId "L1a") "Income" "" Interior
          void (compute (LineId "L2") "Tax" "" Interior (taxTableBandTax table income))
          outputs [LineId "L2"]
    it "emits distinct band and rounding ops and exact table values" $
      case toyForm of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let graph = compileForm frm
              quantizers = [mode | JSON.Node {nodeOp = JSON.OpTaxTableQuantize mode _ _ _} <- Map.elems (JSON.cgNodes graph)]
          length quantizers `shouldBe` 2
          forM_ [(0, 3), (49.999, 3), (50, 8)] $ \(income, expected) ->
            evalGraphNode graph Single income "L2_Tax" `shouldBe` expected
    it "rejects invalid literal band widths at the combinator" $
      forM_ [0, -1] $ \step ->
        case mkTaxTable step (Amount 25) tableId of
          Left err -> err `shouldBe` "mkTaxTable: step must be a positive integer number of dollars"
          Right _ -> expectationFailure "invalid band width accepted"
    -- Since tenforty-yxun.3 an offset is a Rational, so the former nonfinite
    -- cases (1/0, 0/0) cannot be constructed at all; the out-of-band cases
    -- remain the combinator's job.
    it "rejects midpoint offsets outside the band at the combinator" $
      forM_ [-1, 50] $ \offset ->
        case mkTaxTable 50 (Amount offset) tableId of
          Left err -> err `shouldBe` "mkTaxTable: midpoint offset must be finite and inside the band"
          Right _ -> expectationFailure "invalid midpoint accepted"
    it "tracks line references through table quantization" $
      extractLineRefs (taxTableBandTax table (line (LineId "income"))) `shouldBe` Set.singleton (LineId "income")

  describe "Exact literals and graph schema version 3 (tenforty-yxun.3)" $ do
    let exact n d = Aeson.object ["n" Aeson..= T.pack (show (n :: Integer)), "d" Aeson..= T.pack (show (d :: Integer))]
        field k (Aeson.Object o) = KeyMap.lookup (Key.fromText k) o
        field _ _ = Nothing
        compiledValue frm = fromMaybe (error "graph JSON did not decode") (Aeson.decode (compileFormToJSON frm) :: Maybe Aeson.Value)
        literalProbe = form (FormId "literal_probe") 2025 $ do
          income <- input (LineId "L1a") "Income" "" Interior
          void (compute (LineId "L2") "Rate" "" Interior (income .*. rate 0.044))
          void (compute (LineId "L3") "Percent" "" Interior (income .*. percent 4.4))
          void (compute (LineId "L4") "Big" "" Interior (income .+. dollars 1e12))
          void (compute (LineId "L5") "Half" "" Interior (income .+. dollars (-0.5)))
          void (compute (LineId "L6") "Band" "" Interior (TaxTableQuantize TableFloor 25 12.5 income))
          outputs [LineId "L2", LineId "L3", LineId "L4", LineId "L5", LineId "L6"]
        literalsOf v =
          [ value
          | Just (Aeson.Object nodes) <- [field "nodes" v],
            node <- KeyMap.elems nodes,
            Just op <- [field "op" node],
            field "type" op == Just (Aeson.String "literal"),
            Just value <- [field "value" op]
          ]
    it "keeps a decimal rate literal exact: 0.044 is 11/250, never a Double" $
      toRational (unAmount (0.044 :: Amount Rate)) `shouldBe` 11 % 250
    it "keeps percent exact: percent 4.4 is 11/250" $
      case percent 4.4 of
        Lit (Amount a) -> toRational a `shouldBe` 11 % 250
        _ -> expectationFailure "percent did not build a literal"
    it "emits every literal as an exact {n, d} integer-string pair" $
      case literalProbe of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let literals = literalsOf (compiledValue frm)
          forM_ [exact 11 250, exact 1000000000000 1, exact (-1) 2] $ \expected ->
            literals `shouldSatisfy` elem expected
    it "emits tax-table quantize parameters exactly" $
      case literalProbe of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let quantizers =
                [ (field "step" op, field "output_offset" op)
                | Just (Aeson.Object nodes) <- [field "nodes" (compiledValue frm)],
                  node <- KeyMap.elems nodes,
                  Just op <- [field "op" node],
                  field "type" op == Just (Aeson.String "tax_table_quantize")
                ]
          quantizers `shouldBe` [(Just (exact 25 1), Just (exact 25 2))]
    it "marks the graph schema version 3 in its meta" $
      case literalProbe of
        Left err -> expectationFailure (show err)
        Right frm ->
          (field "meta" (compiledValue frm) >>= field "schema_version")
            `shouldBe` Just (Aeson.Number 3)
    forM_ taxYears $ \ty ->
      it ("models every table's top bracket as explicitly unbounded (" <> show (tyYear ty) <> ")") $
        case tyForm ty of
          Left err -> expectationFailure (show err)
          Right frm -> do
            let tables = case field "tables" (compiledValue frm) of
                  Just (Aeson.Object ts) -> KeyMap.elems ts
                  _ -> []
                statusLists t = case field "brackets" t of
                  Just (Aeson.Object bs) -> [xs | Aeson.Array xs <- KeyMap.elems bs]
                  _ -> []
                thresholds xs = mapMaybe (field "threshold") (V.toList xs)
            tables `shouldSatisfy` (not . null)
            forM_ (concatMap statusLists tables) $ \xs -> do
              let ts = thresholds xs
              last ts `shouldBe` Aeson.Null
              filter (== Aeson.Null) (init ts) `shouldBe` []

  describe "Rate literals: percent and rate agree exactly (tenforty-yxun.3)" $ do
    let compiled = [(path, compileForm frm) | (path, Right frm) <- allForms]
        literalValues graph =
          [v | JSON.Node {JSON.nodeOp = JSON.OpLiteral v} <- Map.elems (JSON.cgNodes graph)]
            <> [ JSON.brRate b
               | table <- Map.elems (JSON.cgTables graph),
                 let sb = JSON.btBrackets table,
                 bs <- [JSON.sbSingle sb, JSON.sbMarriedJoint sb, JSON.sbMarriedSeparate sb, JSON.sbHeadOfHousehold sb, JSON.sbQualifyingWidow sb],
                 b <- bs
               ]
        litValue :: Expr Rate -> Maybe Rational
        litValue expr = case expr of
          Lit (Amount a) -> Just a
          _ -> Nothing
        terminatingDecimal r = strip 2 (strip 5 (denominator r)) == 1
          where
            strip f n = if n `mod` f == 0 then strip f (n `div` f) else n
        -- Statutory quotients, not decimals: CA FTB 3506 line 10 reduces the
        -- credit by 50% / 60 (2024) and 50% / 61.92 (2025) per $1,000 step.
        statutoryQuotients =
          [ ("ca_ftb_3506_2024.json", 5 % 6),
            ("ca_ftb_3506_2025.json", 625 % 774)
          ]
    it "covers every compiled form" $
      length compiled `shouldBe` length allForms
    it "percent (100 r) and rate r build the same exact literal, for every literal in every form" $
      forM_ compiled $ \(path, graph) ->
        forM_ (literalValues graph) $ \r ->
          (path, litValue (percent (100 * r))) `shouldBe` (path, litValue (rate r))
    it "every literal in every form is an exact decimal, apart from listed statutory quotients" $
      forM_ compiled $ \(path, graph) ->
        forM_ (literalValues graph) $ \r ->
          (terminatingDecimal r || (path, r) `elem` statutoryQuotients)
            `shouldBe` True

  describe "Whole-dollar rounding lowering (tenforty-s48h.76)" $ do
    let roundedForm = form (FormId "round_probe") 2024 $ do
          income <- input (LineId "L1a") "Income" "" Interior
          void (compute (LineId "L2") "Rounded" "" Interior (roundE income))
          outputs [LineId "L2"]
    it "lowers roundE to one half-up whole-dollar quantize over its operand, with no floor of x + 0.5" $
      case roundedForm of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let nodes = JSON.cgNodes (compileForm frm)
              inputIds = [JSON.nodeId n | n@JSON.Node {JSON.nodeOp = JSON.OpInput} <- Map.elems nodes]
              quantizers = [(mode, step, offset, arg) | JSON.Node {JSON.nodeOp = JSON.OpTaxTableQuantize mode step offset arg} <- Map.elems nodes]
              floors = [() | JSON.Node {JSON.nodeOp = JSON.OpFloor _} <- Map.elems nodes]
              halves = [() | JSON.Node {JSON.nodeOp = JSON.OpLiteral 0.5} <- Map.elems nodes]
          case (inputIds, quantizers) of
            ([inputId], [(TableRound, 1, 0, arg)]) -> arg `shouldBe` inputId
            _ -> expectationFailure ("expected one round quantize over the input, got " <> show quantizers)
          length floors `shouldBe` 0
          length halves `shouldBe` 0

  describe "Form Compilation" $ do
    forM_ taxYears $ \ty ->
      it ("compiles US 1040 " ++ show (tyYear ty) ++ " to valid JSON") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            gmFormId (cgMeta graph) `shouldBe` "us_1040"
            gmYear (cgMeta graph) `shouldBe` tyYear ty
            Map.size (cgNodes graph) `shouldSatisfy` (> 0)
            cgInputs graph `shouldSatisfy` (not . null)
            cgOutputs graph `shouldSatisfy` (not . null)
          Left err -> expectationFailure $ show err

    it "compiles US Schedule 1 2024 to valid JSON" $
      case usSchedule1_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_1"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule 1 2025 to valid JSON" $
      case usSchedule1_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_1"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Schedule 2 2024 to valid JSON" $
      case usSchedule2_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_2"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule 2 2025 to valid JSON" $
      case usSchedule2_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_2"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Schedule 3 2024 to valid JSON" $
      case usSchedule3_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_3"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule 3 2025 to valid JSON" $
      case usSchedule3_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_3"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Schedule A 2024 to valid JSON" $
      case usScheduleA_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_a"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule A 2025 to valid JSON" $
      case usScheduleA_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_a"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Schedule D 2024 to valid JSON" $
      case usScheduleD_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_d"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule D 2025 to valid JSON" $
      case usScheduleD_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_d"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Schedule B 2024 to valid JSON" $
      case usScheduleB_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_b"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule B 2025 to valid JSON" $
      case usScheduleB_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_b"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Schedule SE 2024 to valid JSON" $
      case usScheduleSE_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_se"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Schedule SE 2025 to valid JSON" $
      case usScheduleSE_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_schedule_se"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 2441 2024 to valid JSON" $
      case usForm2441_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_2441"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 2441 2025 to valid JSON" $
      case usForm2441_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_2441"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 6251 2024 to valid JSON" $
      case usForm6251_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_6251"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 6251 2025 to valid JSON" $
      case usForm6251_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_6251"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 8812 2024 to valid JSON" $
      case usForm8812_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8812"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 8812 2025 to valid JSON" $
      case usForm8812_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8812"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 8863 2024 to valid JSON" $
      case usForm8863_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8863"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 8863 2025 to valid JSON" $
      case usForm8863_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8863"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 8995 2024 to valid JSON" $
      case usForm8995_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8995"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 8995 2025 to valid JSON" $
      case usForm8995_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8995"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 8959 2024 to valid JSON" $
      case usForm8959_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8959"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 8959 2025 to valid JSON" $
      case usForm8959_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8959"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles US Form 8960 2024 to valid JSON" $
      case usForm8960_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8960"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles US Form 8960 2025 to valid JSON" $
      case usForm8960_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "us_form_8960"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    forM_ caTaxYears $ \cty ->
      it ("compiles CA 540 " ++ show (caYear cty) ++ " to valid JSON") $
        case caForm cty of
          Right frm -> do
            let graph = compileForm frm
            gmFormId (cgMeta graph) `shouldBe` "ca_540"
            gmYear (cgMeta graph) `shouldBe` caYear cty
            Map.size (cgNodes graph) `shouldSatisfy` (> 0)
            cgInputs graph `shouldSatisfy` (not . null)
            cgOutputs graph `shouldSatisfy` (not . null)
          Left err -> expectationFailure $ show err

    it "compiles CA Schedule CA 2024 to valid JSON" $
      case caScheduleCA_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "ca_schedule_ca"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles CA Schedule CA 2025 to valid JSON" $
      case caScheduleCA_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "ca_schedule_ca"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles CA FTB 3506 2024 to valid JSON" $
      case caFTB3506_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "ca_ftb_3506"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles CA FTB 3506 2025 to valid JSON" $
      case caFTB3506_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "ca_ftb_3506"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

    it "compiles CA FTB 3514 2024 to valid JSON" $
      case caFTB3514_2024 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "ca_ftb_3514"
          gmYear (cgMeta graph) `shouldBe` 2024
        Left err -> expectationFailure $ show err

    it "compiles CA FTB 3514 2025 to valid JSON" $
      case caFTB3514_2025 of
        Right frm -> do
          let graph = compileForm frm
          gmFormId (cgMeta graph) `shouldBe` "ca_ftb_3514"
          gmYear (cgMeta graph) `shouldBe` 2025
        Left err -> expectationFailure $ show err

  describe "Expression extraction" $ do
    it "extracts line references correctly" $ do
      let expr = line "L1" .+. line "L2" .-. line "L1"
          refs = extractLineRefs expr
      refs `shouldBe` Set.fromList ["L1", "L2"]

    it "extracts table references correctly" $ do
      let expr = bracketTax "federal_brackets_2025" (line "L15")
          refs = extractTableRefs expr
      refs `shouldBe` Set.fromList ["federal_brackets_2025"]

  describe "Cross-form imports" $ do
    forM_ caTaxYears $ \cty ->
      it ("CA 540 " ++ show (caYear cty) ++ " imports federal AGI with correct year") $
        case caForm cty of
          Right frm -> do
            let graph = compileForm frm
            -- Check graph-level imports list
            cgImports graph `shouldSatisfy` (not . null)
            cgImports graph `shouldContain` [("us_1040", "L11", caYear cty)]
          Left err -> expectationFailure $ show err

    forM_ caTaxYears $ \cty ->
      it ("CA 540 " ++ show (caYear cty) ++ " has OpImport nodes with correct year") $
        case caForm cty of
          Right frm -> do
            let graph = compileForm frm
                importNodes = filter isImportOp (Map.elems $ cgNodes graph)
            importNodes `shouldSatisfy` (not . null)
            -- All imports should have the form's year
            forM_ importNodes $ \node ->
              case nodeOp node of
                JSON.OpImport _fid _lid yr -> do
                  yr `shouldBe` caYear cty
                _ -> expectationFailure "Expected OpImport"
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports from Schedule D") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldSatisfy` (not . null)
            cgImports graph `shouldContain` [("us_schedule_d", "L21", tyYear ty)]
            cgImports graph `shouldContain` [("us_schedule_d", "L15", tyYear ty)]
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports from Schedule 1") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_schedule_1", "L10", tyYear ty)]
            cgImports graph `shouldContain` [("us_schedule_1", "L26", tyYear ty)]
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports from Schedule 2") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_schedule_2", "L3", tyYear ty)]
            cgImports graph `shouldContain` [("us_schedule_2", "L21", tyYear ty)]
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports from Schedule 3") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_schedule_3", "L8", tyYear ty)]
            cgImports graph `shouldContain` [("us_schedule_3", "L15", tyYear ty)]
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports from Schedule A") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_schedule_a", "L17", tyYear ty)]
          Left err -> expectationFailure $ show err

    it "US Schedule A 2024 imports from 1040 for AGI" $
      case usScheduleA_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_1040", "L11", 2024)]
        Left err -> expectationFailure $ show err

    it "US Schedule A 2025 imports from 1040 for AGI" $
      case usScheduleA_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_1040", "L11", 2025)]
        Left err -> expectationFailure $ show err

    forM_ caTaxYears $ \cty ->
      it ("CA 540 " ++ show (caYear cty) ++ " imports from Schedule CA") $
        case caForm cty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("ca_schedule_ca", "TOTAL_SUB", caYear cty)]
            cgImports graph `shouldContain` [("ca_schedule_ca", "TOTAL_ADD", caYear cty)]
          Left err -> expectationFailure $ show err

    forM_ caTaxYears $ \cty ->
      it ("CA 540 " ++ show (caYear cty) ++ " imports EITC from FTB 3514") $
        case caForm cty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("ca_ftb_3514", "L18", caYear cty)]
          Left err -> expectationFailure $ show err

    it "CA Schedule CA 2024 does not import the QBI deduction: it is taken below federal AGI (tenforty-s48h.44)" $
      case caScheduleCA_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldNotContain` [("us_form_8995", "L16", 2024)]
        Left err -> expectationFailure $ show err

    it "CA Schedule CA 2025 does not import the QBI deduction: it is taken below federal AGI (tenforty-s48h.44)" $
      case caScheduleCA_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldNotContain` [("us_form_8995", "L16", 2025)]
        Left err -> expectationFailure $ show err

    it "CA FTB 3506 2024 imports CA AGI from CA 540" $
      case caFTB3506_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("ca_540", "L17", 2024)]
        Left err -> expectationFailure $ show err

    it "CA FTB 3506 2025 imports CA AGI from CA 540" $
      case caFTB3506_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("ca_540", "L17", 2025)]
        Left err -> expectationFailure $ show err

    it "CA FTB 3514 2024 imports CA AGI from CA 540" $
      case caFTB3514_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("ca_540", "L17", 2024)]
        Left err -> expectationFailure $ show err

    it "CA FTB 3514 2025 imports CA AGI from CA 540" $
      case caFTB3514_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("ca_540", "L17", 2025)]
        Left err -> expectationFailure $ show err

    it "US Schedule 2 2024 imports from Forms 8959 and 8960" $
      case usSchedule2_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_form_8959", "L18", 2024)]
          cgImports graph `shouldContain` [("us_form_8960", "L17", 2024)]
        Left err -> expectationFailure $ show err

    it "US Schedule 2 2025 imports from Forms 8959 and 8960" $
      case usSchedule2_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_form_8959", "L18", 2025)]
          cgImports graph `shouldContain` [("us_form_8960", "L17", 2025)]
        Left err -> expectationFailure $ show err

    it "US Schedule 1 2024 imports SE tax deduction from Schedule SE" $
      case usSchedule1_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_schedule_se", "L11", 2024)]
        Left err -> expectationFailure $ show err

    it "US Schedule 1 2025 imports SE tax deduction from Schedule SE" $
      case usSchedule1_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_schedule_se", "L11", 2025)]
        Left err -> expectationFailure $ show err

    it "US Schedule 2 2024 imports AMT from Form 6251 and SE tax from Schedule SE" $
      case usSchedule2_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_form_6251", "L11", 2024)]
          cgImports graph `shouldContain` [("us_schedule_se", "L10", 2024)]
        Left err -> expectationFailure $ show err

    it "US Schedule 2 2025 imports AMT from Form 6251 and SE tax from Schedule SE" $
      case usSchedule2_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_form_6251", "L11", 2025)]
          cgImports graph `shouldContain` [("us_schedule_se", "L10", 2025)]
        Left err -> expectationFailure $ show err

    it "US Schedule 3 2024 imports dependent care credit and education credits" $
      case usSchedule3_2024 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_form_2441", "L11", 2024)]
          cgImports graph `shouldContain` [("us_form_8863", "L19", 2024)]
        Left err -> expectationFailure $ show err

    it "US Schedule 3 2025 imports dependent care credit and education credits" $
      case usSchedule3_2025 of
        Right frm -> do
          let graph = compileForm frm
          cgImports graph `shouldContain` [("us_form_2441", "L11", 2025)]
          cgImports graph `shouldContain` [("us_form_8863", "L19", 2025)]
        Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports QBI deduction from Form 8995") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_form_8995", "L16", tyYear ty)]
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports CTC from Form 8812") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_form_8812", "L14", tyYear ty)]
            cgImports graph `shouldContain` [("us_form_8812", "L27", tyYear ty)]
          Left err -> expectationFailure $ show err

    forM_ taxYears $ \ty ->
      it ("US 1040 " ++ show (tyYear ty) ++ " imports AOTC from Form 8863") $
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
            cgImports graph `shouldContain` [("us_form_8863", "L9", tyYear ty)]
          Left err -> expectationFailure $ show err

  describe "Resolver import chains" $ do
    -- chain_c imports chain_b's ALIAS, which only imports chain_a's OUT: the
    -- shape of MO line 9 -> 1040 line 27 -> Schedule EIC. Import nodes are
    -- dropped when forms are resolved, so a reference must land on OUT.
    let formA = form "chain_a" 2025 $ do
          _ <- keyOutput "OUT" "out" "The computed line" (dollars 7)
          outputs ["OUT"]
        formB = form "chain_b" 2025 $ do
          _ <- interior "ALIAS" "alias" (importForm (lineRef "chain_a" "OUT"))
          outputs ["ALIAS"]
        formC = form "chain_c" 2025 $ do
          _ <- keyOutput "USE" "use" "Uses the alias" (importForm (lineRef "chain_b" "ALIAS") .+. dollars 2)
          outputs ["USE"]
        formP = form "cycle_p" 2025 $ do
          _ <- interior "ALIAS" "alias" (importForm (lineRef "cycle_q" "ALIAS"))
          outputs ["ALIAS"]
        formQ = form "cycle_q" 2025 $ do
          _ <- interior "ALIAS" "alias" (importForm (lineRef "cycle_p" "ALIAS"))
          outputs ["ALIAS"]
        formR = form "cycle_r" 2025 $ do
          _ <- keyOutput "USE" "use" "Uses the cycle" (importForm (lineRef "cycle_p" "ALIAS") .+. dollars 1)
          outputs ["USE"]
        compiled = map (either (error . show) compileForm)

    it "follows an import of an import to the computing node" $ do
      let resolved = JSON.resolveForms (compiled [formA, formB, formC])
          nodes = cgNodes resolved
          named prefix = [nodeId n | n <- Map.elems nodes, Just nm <- [nodeName n], prefix `T.isPrefixOf` nm]
          operands n = case nodeOp n of
            JSON.OpAdd a b -> [a, b]
            _ -> []
      forM_ (Map.elems nodes) $ \n ->
        forM_ (operands n) $ \operand -> Map.member operand nodes `shouldBe` True
      case named "chain_c_USE" of
        [useId] -> do
          let use = nodes Map.! useId
          operands use `shouldSatisfy` any (`elem` named "chain_a_OUT")
          evalGraphNode resolved Single 0 "chain_c_USE" `shouldBe` 9
        other -> expectationFailure ("expected one chain_c_USE node, got " <> show other)

    it "rejects cyclic cross-form imports" $
      evaluate (length (show (cgNodes (JSON.resolveForms (compiled [formP, formQ, formR])))))
        `shouldThrow` errorCall "resolveForms: cyclic cross-form imports"

  describe "Standard deduction" $ do
    it "2024 Single is $14,600" $
      forStatus standardDeduction2024 Single `shouldBe` 14600

    it "2024 Married Filing Jointly is $29,200" $
      forStatus standardDeduction2024 MarriedJoint `shouldBe` 29200

    it "2024 Head of Household is $21,900" $
      forStatus standardDeduction2024 HeadOfHousehold `shouldBe` 21900

    it "2025 Single is $15,750" $
      forStatus standardDeduction2025 Single `shouldBe` 15750

    it "2025 Married Filing Jointly is $31,500" $
      forStatus standardDeduction2025 MarriedJoint `shouldBe` 31500

    it "2025 Head of Household is $23,625" $
      forStatus standardDeduction2025 HeadOfHousehold `shouldBe` 23625

  describe "California standard deduction" $ do
    it "2024 Single is $5,540" $
      forStatus caStandardDeduction2024 Single `shouldBe` 5540

    it "2024 Married Filing Jointly is $11,080" $
      forStatus caStandardDeduction2024 MarriedJoint `shouldBe` 11080

    it "2024 Head of Household is $11,080" $
      forStatus caStandardDeduction2024 HeadOfHousehold `shouldBe` 11080

    it "2025 Single is $5,706" $
      forStatus caStandardDeduction2025 Single `shouldBe` 5706

    it "2025 Married Filing Jointly is $11,412" $
      forStatus caStandardDeduction2025 MarriedJoint `shouldBe` 11412

    it "2025 Head of Household is $11,412" $
      forStatus caStandardDeduction2025 HeadOfHousehold `shouldBe` 11412

  HsaHouseholds2026.spec
  SaverHouseholds2026.spec
  SEHouseholds2026.spec
  ScheduleSE2026Spec.spec

  describe "E2E Compiled Form Properties" $ do
    forM_ taxYears $ \ty -> do
      let yr = show (tyYear ty)

      it ("zero income = zero tax (" ++ yr ++ ")") $
        forAll (elements allFilingStatuses) $ \status ->
          case tyForm ty of
            Right frm ->
              let graph = compileForm frm
                  tax = evalGraph graph status 0
               in tax == 0
            Left _ -> False

      it ("tax > 0 when wages exceed standard deduction (" ++ yr ++ ")") $
        property $
          forAll (elements allFilingStatuses) $ \status ->
            case tyForm ty of
              Right frm ->
                let graph = compileForm frm
                    stdDed = forStatus (tyStdDed ty) status
                    wages = fromRational (unAmount stdDed) + 10000
                    tax = evalGraph graph status wages
                 in tax > 0
              Left _ -> False

      it ("tax is monotonically increasing with wages (" ++ yr ++ ")") $
        withNumTests n $
          property $
            \(Positive base) (Positive extra) ->
              forAll (elements allFilingStatuses) $ \status ->
                case tyForm ty of
                  Right frm ->
                    let graph = compileForm frm
                        tax1 = evalGraph graph status base
                        tax2 = evalGraph graph status (base + extra)
                     in tax2 >= tax1
                  Left _ -> False

      it ("taxable income <= AGI (" ++ yr ++ ")") $
        withNumTests n $
          property $
            \(Positive wages) ->
              forAll (elements allFilingStatuses) $ \status ->
                case tyForm ty of
                  Right frm ->
                    let graph = compileForm frm
                        (agi, taxableInc, _) = evalGraphDetailed graph status wages
                     in taxableInc <= agi
                  Left _ -> False

      it ("tax <= taxable income (" ++ yr ++ ")") $
        withNumTests n $
          property $
            \(Positive wages) ->
              forAll (elements allFilingStatuses) $ \status ->
                case tyForm ty of
                  Right frm ->
                    let graph = compileForm frm
                        (_, taxableInc, tax) = evalGraphDetailed graph status wages
                     in tax <= taxableInc
                  Left _ -> False

      it ("effective rate <= 37% top marginal rate (" ++ yr ++ ")") $
        withNumTests n $
          property $
            forAll (choose (1, 10_000_000)) $ \wages ->
              forAll (elements allFilingStatuses) $ \status ->
                case tyForm ty of
                  Right frm ->
                    let graph = compileForm frm
                        tax = evalGraph graph status wages
                        effectiveRate = tax / wages
                     in effectiveRate <= 0.37
                  Left _ -> False

      it ("all outputs non-negative (" ++ yr ++ ")") $
        withNumTests n $
          property $
            \(Positive wages) ->
              forAll (elements allFilingStatuses) $ \status ->
                case tyForm ty of
                  Right frm ->
                    let graph = compileForm frm
                        (agi, taxableInc, tax) = evalGraphDetailed graph status wages
                     in agi >= 0 && taxableInc >= 0 && tax >= 0
                  Left _ -> False

      it ("MFJ tax <= Single tax for same income (" ++ yr ++ ")") $
        withNumTests (n `div` 2) $
          property $
            forAll (choose (50_000, 500_000)) $ \wages ->
              case tyForm ty of
                Right frm ->
                  let graph = compileForm frm
                      taxSingle = evalGraph graph Single wages
                      taxMFJ = evalGraph graph MarriedJoint wages
                   in taxMFJ <= taxSingle
                Left _ -> False

      it ("tax at bracket boundaries is correct (" ++ yr ++ " Single)") $ do
        case tyForm ty of
          Right frm -> do
            let graph = compileForm frm
                stdDed = fromRational (unAmount (forStatus (tyStdDed ty) Single))
                -- Test just above standard deduction (10% bracket)
                tax1 = evalGraph graph Single (stdDed + 100)
            -- Should be ~$10 (10% of $100)
            tax1 `shouldSatisfy` (\t -> t >= 9 && t <= 11)
          Left err -> expectationFailure $ show err

instance Arbitrary FilingStatus where
  arbitrary = elements allFilingStatuses

isImportOp :: Node -> Bool
isImportOp node = case nodeOp node of
  JSON.OpImport {} -> True
  _ -> False
