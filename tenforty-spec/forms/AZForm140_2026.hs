-- | Calendar-year resident Form 140, without the small business election.
-- https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2026_140_f.pdf
-- https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2026_140_i.pdf
module AZForm140_2026 (az140, arizonaInputs) where

import Data.Text (Text)
import TenForty

arizonaInputs :: [Text]
arizonaInputs = map ("az_140_" <>) ["OtherMuni", "Treasury", "LaterNet", "GainCap", "KeepSalt", "PublicA", "PublicB", "Military", "Parents", "Young", "Older", "Itemize", "Gifts", "Medical", "AllowedMedical", "Care", "CareCredit", "Withheld", "Estimated", "Extension"]

az140 :: Either FormError Form
az140 = form "az_140" 2026 $ do
  let amount k = keyInput k "amount"
      zero = dollars 0
      one = dollars 1
      -- Box 5 on page 5 of the instructions includes federal qualifying widows.
      status s j m h = byStatusE (fmap dollars (byStatus s j m h h))
      fed f k = importForm (lineRef f k)
      schedule = fed "us_schedule_1a"
      cell k = interior k "amount"
  muni <- amount "OtherMuni" "Federally exempt non-Arizona municipal interest"
  treasury <- amount "Treasury" "Direct US obligations included in federal AGI"
  later <- amount "LaterNet" "Signed long-term net from verified post-2011 assets"
  gainCap <- amount "GainCap" "R4-B: limit the worksheet net to the long-term gain included in federal AGI"
  keepSalt <- amount "KeepSalt" "SALT_B: carry federal Schedule A without an Arizona Schedule A trigger"
  publicA <- amount "PublicA" "Filer taxable federal or Arizona public pension"
  publicB <- amount "PublicB" "Joint spouse taxable federal or Arizona public pension"
  military <- amount "Military" "Taxable uniformed services retirement"
  parents <- amount "Parents" "Qualifying resident parents claimed on line 41"
  young <- amount "Young" "Box 10a"
  older <- amount "Older" "Box 10b"
  itemize <- amount "Itemize" "Line 43: standard (0), itemized (1), standard disallowed (2)"
  gifts <- amount "Gifts" "Allowed page 3 gifts after Arizona credits"
  let federalA = roundE (fed "us_schedule_a" "L18")
      salt = roundE (fed "us_schedule_a" "L5e")
  medical <- amount "Medical" "Arizona Schedule A line 4"
  allowed <- amount "AllowedMedical" "Arizona Schedule A line 5"
  care <- amount "Care" "Section 21 care expenses"
  careCredit <- amount "CareCredit" "Federal credit on those expenses"
  withheld <- amount "Withheld" "Arizona withholding"
  estimated <- amount "Estimated" "Estimated payments"
  extension <- amount "Extension" "Extension payment"

  agi <- cell "L12" (roundE (fed "us_1040" "L11a"))
  addition <- cell "L15" muni
  subtotal <- cell "L19" (agi .+. addition)
  -- Page 32 excludes short-term amounts from the acquisition-date worksheet.
  net <- cell "L20" (roundE (fed "us_schedule_d" "Allowed"))
  _ <- cell "L21" (roundE (fed "us_schedule_d" "L7"))
  longTerm <- cell "L22" (roundE (fed "us_schedule_d" "L15"))
  let capped = smallerOf later (smallerOf net longTerm)
  eligible <- cell "L23" (max0 (ifPos gainCap capped later))
  gain <- cell "L24" (roundE (eligible .*. rate 0.25))
  us <- cell "L28" treasury
  let pension = smallerOf (dollars 2500)
  government <- cell "L29a" (pension publicA .+. pension publicB)
  uniformed <- cell "L29b" military
  benefits <- cell "L30" (roundE (fed "wages" "L6b"))
  balance <- cell "L35" (subtotal .-. sumOf [gain, us, government, uniformed, benefits])
  -- Other subtractions T, U, V and X, instructions page 20.
  adjustments <- cell "L36" (sumOf [roundE (schedule "L15"), roundE (schedule "L27"), roundE (schedule "L43"), care `subtractNotBelowZero` careCredit])
  adjusted <- cell "L37" (balance .-. adjustments)
  age <- cell "L38" ((schedule "Filer65" .+. schedule "Spouse65") .*. rate 2100)
  blind <- cell "L39" ((fed "wages" "FilerBlind" .+. fed "wages" "SpouseBlind") .*. rate 1500)
  parent <- cell "L41" (parents .*. rate 10000)
  let exemptions = sumOf [age, blind, parent]
  income <- cell "L42" (adjusted `subtractNotBelowZero` exemptions)

  -- https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2026_140SCHA_f.pdf
  -- Schedule A lines 1-7 and 12-18, without credit adjustments.
  saltReduction <- cell "A3" (ifPos keepSalt zero (salt `subtractNotBelowZero` status 10000 10000 5000 10000))
  itemized <- cell "A18" (max0 (federalA .+. medical .-. allowed .-. saltReduction))
  deduction <- cell "L43" (ifGte itemize (dollars 2) zero (ifPos itemize itemized (status 16100 32200 16100 24150)))
  charity <- cell "L44" (ifPos itemize zero (smallerOf gifts (status 1000 2000 1000 1000)))
  taxable <- cell "L45" (income `subtractNotBelowZero` (deduction .+. charity))
  tax <- cell "L46" (roundE (taxable .*. rate 0.025))

  -- Page 22, Tables I-V. AGI has already been entered in whole dollars.
  let excess = agi `subtractNotBelowZero` status 200000 400000 200000 200000
      steps = floorE (one .*. ((excess .+. dollars 999) ./. dollars 1000))
      full = young .*. rate 125 .+. older .*. rate 25
  dependent <- cell "L49" (roundE (full `subtractNotBelowZero` (full .*. (steps ./. one) .*. rate 0.05)))
  -- Page 23 uses line 42 plus exemptions, even when line 42 was floored.
  let count = sumOf [young, older, parents]
      band n ceilingAmount = ifGte count (dollars n) (dollars ceilingAmount)
      joint = band 4 31000 (band 3 27300 (band 2 23600 (dollars 20000)))
      headLimit = band 5 26575 (band 4 25200 (band 3 23800 (band 2 20135 (dollars 20000))))
      limit = byStatusE (byStatus (dollars 10000) joint (dollars 10000) headLimit headLimit)
      people = count .+. status 1 2 1 1
      cap = status 120 240 120 240
  family <- cell "L50" (ifGte limit (income .+. exemptions) (smallerOf cap (people .*. rate 40)) zero)
  liability <- cell "L52" (tax `subtractNotBelowZero` (dependent .+. family))
  -- Pages 25-26. The adapter requires an eligible household, including all dependents.
  excise <- cell "L56" (ifGte (status 12500 25000 12500 25000) agi (smallerOf (dollars 100) (people .*. rate 25)) zero)
  payments <- cell "L59" (sumOf [withheld, estimated, extension, excise])
  _ <- cell "L60" (liability `subtractNotBelowZero` payments)
  _ <- cell "L61" (payments `subtractNotBelowZero` liability)
  outputs ["L42", "L45", "L46", "L52", "L56", "L59", "L60", "L61"]
