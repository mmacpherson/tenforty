module TenForty.Concepts
  ( Concept (..),
    Unit (..),
    Ownership (..),
    Meaning (..),
    concepts,
    contextFields,
    derivedFields,
  )
where

import Data.Text (Text)

data Unit = Money | NumberOfPeople | Boolean
  deriving stock (Eq, Show)

data Ownership = Household | Person
  deriving stock (Eq, Show)

data Meaning = Gross | Net | Amount | Indicator | Population | Derived
  deriving stock (Eq, Show)

data Concept = Concept
  { conceptId :: Text,
    conceptField :: Text,
    conceptUnit :: Unit,
    conceptOwnership :: Ownership,
    conceptMeaning :: Meaning,
    conceptAliases :: [Text],
    -- | The public input refuses a negative amount (Money concepts only).
    conceptNonnegative :: Bool
  }
  deriving stock (Eq, Show)

contextFields :: [Text]
contextFields = ["year", "state", "filing_status", "standard_or_itemized"]

derivedFields :: [Text]
derivedFields =
  [ "ma_contribution_deduction",
    "ma_interest_and_dividends",
    "oh_exemption_count",
    "schedule_se_ss_wages",
    "schedule_se_filer_profit",
    "schedule_se_split",
    "schedule_8812_qualifying_children",
    "schedule_eic_qualifying_children",
    "schedule_eic_eligible",
    "schedule_8812_other_dependents",
    "schedule_a_other_deductions",
    "schedule_a_other_itemized",
    "schedule_a_state_and_local_taxes"
  ]

concepts :: [Concept]
concepts =
  [ household "dependent-count" "num_dependents" NumberOfPeople Population,
    household "ctc-dependent-count" "num_ctc_dependents" NumberOfPeople Population,
    household "eitc-child-count" "num_eitc_children" NumberOfPeople Population,
    household "eitc-eligibility" "eitc_eligible" Boolean Indicator,
    nonnegative (money "wages" "w2_income" Gross),
    money "taxable-interest" "taxable_interest" Gross,
    nonnegative (money "tax-exempt-interest" "tax_exempt_interest" Gross),
    money "qualified-dividends" "qualified_dividends" Gross,
    money "ordinary-dividends" "ordinary_dividends" Gross,
    money "short-term-gain" "short_term_capital_gains" Net,
    money "long-term-gain" "long_term_capital_gains" Net,
    nonnegative (money "collectibles-gain" "collectibles_gain" Gross),
    nonnegative (money "unrecaptured-section-1250-gain" "unrecaptured_section_1250_gain" Gross),
    money "business-income" "self_employment_income" Net,
    nonnegative (money "qbi-wages" "qbi_w2_wages" Gross),
    nonnegative (money "qbi-ubia" "qbi_ubia" Amount),
    household "qbi-sstb" "qbi_is_sstb" Boolean Indicator,
    money "rental-income" "rental_income" Net,
    money "other-schedule-1-income" "schedule_1_income" Net,
    money "itemized-deductions" "itemized_deductions" Amount,
    (money "federal-itemized" "federal_itemized" Derived) {conceptAliases = ["itemized_amt_difference"]},
    nonnegative (money "state-and-local-taxes" "state_and_local_taxes" Amount),
    nonnegative (money "qualified-tips" "qualified_tips" Gross),
    nonnegative (money "qualified-overtime" "qualified_overtime" Gross),
    nonnegative (money "vehicle-loan-interest" "vehicle_loan_interest" Amount),
    Concept "filer-age-65" "filer_65_or_older" Boolean Person Indicator [] False,
    Concept "spouse-age-65" "spouse_65_or_older" Boolean Person Indicator [] False,
    Concept "filer-blind" "filer_blind" Boolean Person Indicator [] False,
    Concept "spouse-blind" "spouse_blind" Boolean Person Indicator [] False,
    Concept "filer-claimable-as-dependent" "filer_claimable_as_dependent" Boolean Person Indicator [] False,
    Concept "spouse-claimable-as-dependent" "spouse_claimable_as_dependent" Boolean Person Indicator [] False,
    nonnegative (money "social-security-benefits" "social_security_benefits" Gross),
    nonnegative (money "ira-distributions" "ira_distributions" Gross),
    nonnegative (money "taxable-ira-distributions" "taxable_ira_distributions" Gross),
    nonnegative (money "pensions" "pensions" Gross),
    nonnegative (money "taxable-pensions" "taxable_pensions" Gross),
    nonnegative (money "unemployment-compensation" "unemployment_compensation" Gross),
    household "apart-last-six-months" "apart_last_six_months" Boolean Indicator,
    household "separation-agreement-or-decree" "separation_agreement_or_decree" Boolean Indicator,
    household "separate-homes-at-year-end" "separate_homes_at_year_end" Boolean Indicator,
    household "lived-with-spouse" "lived_with_spouse" Boolean Indicator,
    money "state-adjustment" "state_adjustment" Net,
    money "incentive-stock-option-gain" "incentive_stock_option_gains" Net,
    money "dependent-exemption-amount" "dependent_exemptions" Amount,
    household "ctc-qualifying-children" "schedule_8812_qualifying_children" NumberOfPeople Derived,
    household "ctc-other-dependents" "schedule_8812_other_dependents" NumberOfPeople Derived,
    household "eitc-qualifying-children" "schedule_eic_qualifying_children" NumberOfPeople Derived,
    household "eitc-eligible-determined" "schedule_eic_eligible" Boolean Derived,
    Concept "filer-business-income" "filer_self_employment_income" Money Person Net [] False,
    Concept "spouse-business-income" "spouse_self_employment_income" Money Person Net [] False,
    nonnegative (Concept "filer-ss-wages" "filer_social_security_wages" Money Person Gross [] False),
    nonnegative (Concept "spouse-ss-wages" "spouse_social_security_wages" Money Person Gross [] False),
    Concept "se-filer-ss-wages" "schedule_se_ss_wages" Money Person Derived [] False,
    Concept "se-filer-profit" "schedule_se_filer_profit" Money Person Derived [] False,
    household "se-split" "schedule_se_split" Boolean Derived
  ]
  where
    household ident field unit meaning = Concept ident field unit Household meaning [] False
    money ident field = household ident field Money
    nonnegative concept = concept {conceptNonnegative = True}
