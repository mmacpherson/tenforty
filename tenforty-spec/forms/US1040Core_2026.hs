-- | Arithmetic on supplied 2026 Form 1040 lines, through line 24c.
-- The caller establishes the tax method and supplies every schedule amount,
-- including explicit zeros. Eligibility and worksheet selection are separate.
-- https://www.irs.gov/pub/irs-pdf/f1040.pdf pp. 1–2
module US1040Core_2026 (TaxRoute (..), prepare1040, ordinary1040, ordinary1040With) where

import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import FederalTaxTable (form1040TaxOnAmount)
import Tables2026 (federalBracketsTable2026)
import TenForty

data TaxRoute = Ordinary | Preferential | OtherWorksheet | Undetermined
  deriving (Eq, Show)

prepare1040 :: TaxRoute -> Map.Map Text Double -> Either String (ComputationGraph, Map.Map Text Double)
prepare1040 route amounts = do
  unless (route == Ordinary) $ Left ("Unsupported 2026 tax route: " ++ show route)
  frm <- either (Left . show) Right ordinary1040
  let required = map (unLineId . lineId) (formInputs frm)
  mapM_ (\key -> unless (Map.member key amounts) $ Left ("Missing Form 1040 input: " ++ show key)) required
  unless (Map.size amounts == length required) (Left "Unexpected Form 1040 input")
  unless (all (\x -> not (isNaN x || isInfinite x)) amounts) (Left "Nonfinite Form 1040 input")
  pure (compileForm frm, amounts)

ordinary1040 :: Either FormError Form
ordinary1040 = ordinary1040With [] (pure . form1040TaxOnAmount "federal_brackets_2026") (.-.) (const id) (const id) (keyInput "L17" "additional_income_tax" "Schedule 2 line 3")

ordinary1040With :: [LineId] -> (Expr Dollars -> FormBuilder (Expr Dollars)) -> (Expr Dollars -> Expr Dollars -> Expr Dollars) -> (Expr Dollars -> Expr Dollars -> Expr Dollars) -> (Expr Dollars -> Expr Dollars -> Expr Dollars) -> FormBuilder (Expr Dollars) -> Either FormError Form
ordinary1040With transfers taxMethod adjustedIncome afterDeductions afterCredits additionalTax = form "us_1040" 2026 $ do
  defineTable federalBracketsTable2026
  income <- keyInput "L9" "income" "Total income"
  adjustments <- keyInput "L10" "adjustments" "Adjustments to income"
  agi <- interior "L11a" "agi" (adjustedIncome income adjustments)
  deduction <- keyInput "L12e" "deduction" "Standard or itemized deduction"
  charity <- keyInput "L12f" "charity" "Charitable deduction for non-itemizers"
  additional <- keyInput "L13a" "additional" "Schedule 1-A line 44"
  business <- keyInput "L13b" "qbi" "Qualified business income deduction"
  l14 <- interior "L14" "deductions" (sumOf [deduction, charity, additional, business])
  -- Line 11b carries line 11a unchanged.
  taxable <- interior "L15" "taxable_income" (afterDeductions additional (agi `subtractNotBelowZero` l14))
  tax <- taxMethod taxable >>= interior "L16" "ordinary_tax"
  l17 <- additionalTax
  l18 <- interior "L18" "tax_before_credits" (tax .+. l17)
  children <- keyInput "L19" "dependent_credits" "Schedule 8812 credits"
  credits <- keyInput "L20" "other_credits" "Schedule 3 line 8"
  l21 <- interior "L21" "credits" (children .+. credits)
  l22 <- interior "L22" "tax_after_credits" (afterCredits children (l18 `subtractNotBelowZero` l21))
  l23 <- keyInput "L23" "additional_taxes" "Schedule 2 line 21"
  total <- keyOutput "L24a" "total_tax" "Total tax" (l22 .+. l23)
  l24b <- keyInput "L24b" "form_1062" "Form 1062 line 15"
  _ <- keyOutput "L24c" "combined" "Sum of lines 24a and 24b" (total .+. l24b)
  _ <-
    keyOutput "L15BracketRate" "ordinary_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. bracketRateAt federalBracketsTable2026 taxable
  outputs $ transfers ++ ["L11a", "L12e", "L14", "L15", "L16", "L18", "L24a", "L24c", "L15BracketRate"]
