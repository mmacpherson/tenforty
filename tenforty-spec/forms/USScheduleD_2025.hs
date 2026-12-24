{-# LANGUAGE OverloadedStrings #-}

module USScheduleD_2025
  ( usScheduleD_2025,
  )
where

import TenForty

usScheduleD_2025 :: Either FormError Form
usScheduleD_2025 = form "us_schedule_d" 2025 $ do
  -- Part I: Short-Term Capital Gains and Losses
  l1a <- keyInput "L1a" "short_term_totals" "Short-term totals from Form 8949 Box A"
  bindsConcept browserInput "L1a" "short-term-gain"
  l1b <- keyInput "L1b" "short_term_basis_reported" "Short-term basis reported to IRS"
  l2 <- keyInput "L2" "short_term_8949_box_b" "Short-term from 8949 Box B"
  l3 <- keyInput "L3" "short_term_8949_box_c" "Short-term from 8949 Box C"
  l4 <- keyInput "L4" "short_term_from_k1" "Short-term from Schedule K-1"
  l5 <- keyInput "L5" "short_term_carryover" "Short-term loss carryover from prior year"
  l6 <- keyInput "L6" "short_term_other" "Other short-term gains/losses"
  l7 <-
    keyOutput "L7" "net_short_term" "Net short-term capital gain or loss" $
      sumOf [l1a, l1b, l2, l3, l4, l5, l6]

  -- Part II: Long-Term Capital Gains and Losses
  l8a <- keyInput "L8a" "long_term_totals" "Long-term totals from Form 8949 Box D"
  bindsConcept browserInput "L8a" "long-term-gain"
  l8b <- keyInput "L8b" "long_term_basis_reported" "Long-term basis reported to IRS"
  l9 <- keyInput "L9" "long_term_8949_box_e" "Long-term from 8949 Box E"
  l10 <- keyInput "L10" "long_term_8949_box_f" "Long-term from 8949 Box F"
  l11 <- keyInput "L11" "long_term_from_k1" "Long-term from Schedule K-1"
  l12 <- keyInput "L12" "long_term_carryover" "Long-term loss carryover from prior year"
  l13 <- keyInput "L13" "capital_gain_distributions" "Capital gain distributions"
  l14 <- keyInput "L14" "long_term_other" "Other long-term gains/losses"
  l15 <-
    keyOutput "L15" "net_long_term" "Net long-term capital gain or loss" $
      sumOf [l8a, l8b, l9, l10, l11, l12, l13, l14]

  -- Part III: Summary
  l16 <-
    keyOutput "L16" "net_capital_gain_loss" "Net capital gain or loss" $
      l7 .+. l15

  -- Line 21: the section 1211(b) limitation. A net capital LOSS is
  -- deductible against ordinary income only up to $3,000 ($1,500 MFS); the
  -- rest carries forward. A gain passes through unchanged. `maxE l16 negCap`
  -- captures both: for a gain it returns line 16, for a loss it floors the
  -- deduction at the cap. This capped figure is what flows to Form 1040
  -- line 7 (and thence Form 8960 line 5a). Line 16 stays the true net for
  -- the Qualified Dividends worksheet's smaller-of-15-or-16 test.
  _l21 <-
    keyOutput "L21" "allowable_capital_loss" "Allowable capital gain or (loss) after the section 1211(b) limitation" $
      maxE l16 $
        byStatusE $
          ByStatus
            { bsSingle = dollars (-3000),
              bsMarriedJoint = dollars (-3000),
              bsMarriedSeparate = dollars (-1500),
              bsHeadOfHousehold = dollars (-3000),
              bsQualifyingWidow = dollars (-3000)
            }

  -- Schedule D lines 1a-6 and 8a-14: check each signed fact before netting.
  _capitalFactsMagnitude <-
    keyOutput "CapitalFactsMagnitude" "capital_facts_magnitude" "Magnitude of individual capital facts before netting" $
      sumOf $
        fmap
          (\amount -> greaterOf amount (dollars 0 .-. amount))
          [l1a, l1b, l2, l3, l4, l5, l6, l8a, l8b, l9, l10, l11, l12, l13, l14]

  outputs ["L1a", "L7", "L8a", "L15", "L16", "L21", "CapitalFactsMagnitude"]
