-- | Full-year Form 500, IT-511 pp. 16-19, 21-24, 37 and Schedule 1 page 2.
-- https://dor.georgia.gov/document/document/2026-it-511-individual-income-tax-booklet/download
module GAForm500_2026 (ga500, georgiaInputs) where

import Data.String (fromString)
import Data.Text (Text)
import TenForty

georgiaInputs :: [Text]
georgiaInputs = map ("ga_500_" <>) ["AgeA", "AgeB", "DisabledA", "DisabledB", "WagesA", "WagesB", "IncomeA", "IncomeB", "OtherMuni", "Treasury", "Dependents", "Children", "UnderSix", "LowClaim", "JointLimit", "Itemizer", "Withheld", "Estimated"]

ga500 :: Either FormError Form
ga500 = form "ga_500" 2026 $ do
  let amount k = keyInput k "amount"
      cell k = interior k "amount"
      federal f k = importForm (lineRef f k)
      zero = dollars 0
      one = dollars 1
      status s j m = byStatusE (fmap dollars (byStatus s j m s s))
      senior age = ifGte age (dollars 65) one zero
      -- Schedule 1 page 2. Never share unused earned income or exclusion.
      retirement owner = do
        age <- amount (fromString ("Age" <> owner)) "Age at year end"
        disabled <- amount (fromString ("Disabled" <> owner)) "Permanent disability preventing gainful employment"
        wages <- amount (fromString ("Wages" <> owner)) "Earned income of this spouse"
        income <- amount (fromString ("Income" <> owner)) "Georgia taxable investment and retirement income"
        let early = ifGte age (dollars 62) one disabled
            limit = ifPos (senior age) (dollars 65000) (ifPos early (dollars 35000) zero)
        earned <- cell (fromString ("Earned" <> owner)) (smallerOf (roundE wages) (dollars 5000))
        exclusion <- cell (fromString ("Retirement" <> owner)) (smallerOf limit (earned .+. income))
        pure (senior age, exclusion)
  (olderA, first) <- retirement "A"
  (olderB, second) <- retirement "B"
  municipal <- amount "OtherMuni" "Interest from other states exempt federally"
  treasury <- amount "Treasury" "Direct US obligation interest included federally"
  deps <- amount "Dependents" "Georgia dependents on line 7c"
  children <- amount "Children" "Natural or legally adopted dependent children"
  young <- amount "UnderSix" "IND-CR 215 eligible children under six on December 31"
  claim <- amount "LowClaim" "Eligible low-income credit claimed on time"
  jointLimit <- amount "JointLimit" "Separate filer's available joint credit limit"
  credit <- amount "Itemizer" "Eligible itemizer credit claimed before tax limit"
  withheld <- amount "Withheld" "Line 24 withholding"
  estimated <- amount "Estimated" "Line 26 payments"
  agi <- cell "L8" (roundE (federal "us_1040" "L11a"))
  benefits <- cell "Benefits" (roundE (federal "wages" "L6b"))
  change <- cell "L9" (municipal .-. sumOf [treasury, benefits, first, second])
  adjusted <- cell "L10" (agi .+. change)
  let schedule = federal "us_schedule_a"
      selected = schedule "Selected"
  standard <- cell "L11" (ifPos selected zero (status 15000 30000 15000))
  itemized <- cell "L12a" (ifPos selected (roundE (schedule "L18")) zero)
  adjustment <- cell "L12b" (ifPos selected (roundE (schedule "L5e") `subtractNotBelowZero` status 10000 10000 5000) zero)
  allowed <- cell "L12c" (itemized .-. adjustment)
  balance <- cell "L13" (adjusted .-. standard .-. allowed)
  dependents <- cell "L14" (deps .*. rate 5000)
  taxable <- cell "L15c" (balance .-. dependents)
  let rawTax = max0 taxable .*. rate 0.0499
  let band lower value = ifGte agi (dollars lower) (dollars value)
      unit = band 20000 0 (band 15000 5 (band 10000 8 (band 8000 14 (band 6000 20 (dollars 26)))))
      people = sumOf [status 1 2 1, children, olderA, olderB]
  count <- cell "L17a" (ifPos claim people zero)
  each <- cell "L17b" (ifPos claim unit zero)
  let low = count .*. (each ./. dollars 1)
  reduced <- cell "L17c" (ifPos (status 0 0 1) (smallerOf low jointLimit) low)
  payments <- cell "L28" (withheld .+. estimated)
  let settle suffix rounded = do
        tax <- cell (fromString ("L16" <> suffix)) rounded
        itemizer <- cell (fromString ("L19" <> suffix)) (smallerOf tax credit)
        let prior = smallerOf tax (reduced .+. itemizer)
        child <- cell (fromString ("L20" <> suffix)) (smallerOf (tax .-. prior) (young .*. rate 250))
        credits <- cell (fromString ("L22" <> suffix)) (prior .+. child)
        liability <- cell (fromString ("L23" <> suffix)) (tax .-. credits)
        _ <- cell (fromString ("L29" <> suffix)) (liability `subtractNotBelowZero` payments)
        _ <- cell (fromString ("L30" <> suffix)) (payments `subtractNotBelowZero` liability)
        pure ()
  settle "" (roundE rawTax)
  let whole = floorE rawTax
  settle "HalfDown" (ifPos (rawTax .-. whole .-. (one .*. rate 0.5)) (whole .+. one) whole)
  outputs ["L10", "L15c", "L16", "L23", "L29", "L30"]
