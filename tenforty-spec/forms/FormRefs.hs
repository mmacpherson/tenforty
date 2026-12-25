-- | Typed cross-form output handles.
--
-- This module imports no form module, so importers reference these handles
-- without depending on the exporting form's module — the form-module graph
-- stays acyclic even where two forms reference each other's lines. Each
-- handle names a (form, line); the importing form's year fixes resolution.
module FormRefs where

import TenForty (Dollars, LineRef, lineRef)

ca540L17 :: LineRef Dollars
ca540L17 = lineRef "ca_540" "L17"

caFtb3514L18 :: LineRef Dollars
caFtb3514L18 = lineRef "ca_ftb_3514" "L18"

caScheduleCaTotalAdd :: LineRef Dollars
caScheduleCaTotalAdd = lineRef "ca_schedule_ca" "TOTAL_ADD"

caScheduleCaTotalSub :: LineRef Dollars
caScheduleCaTotalSub = lineRef "ca_schedule_ca" "TOTAL_SUB"

us1040L11 :: LineRef Dollars
us1040L11 = lineRef "us_1040" "L11"

-- | Derived magnitudes of individually checked facts, not net income.
us1040NonWageIncomeMagnitude :: LineRef Dollars
us1040NonWageIncomeMagnitude = lineRef "us_1040" "NonWageIncomeMagnitude"

usSchedule1IncomeAdjustmentMagnitude :: LineRef Dollars
usSchedule1IncomeAdjustmentMagnitude = lineRef "us_schedule_1" "IncomeAdjustmentMagnitude"

usScheduleDCapitalFactsMagnitude :: LineRef Dollars
usScheduleDCapitalFactsMagnitude = lineRef "us_schedule_d" "CapitalFactsMagnitude"

-- | Age-65 checkboxes (Form 1040 line 12a in 2025; the page-1 Standard
-- Deduction boxes in 2024), one when checked.
us1040Filer65 :: LineRef Dollars
us1040Filer65 = lineRef "us_1040" "Filer65"

us1040Spouse65 :: LineRef Dollars
us1040Spouse65 = lineRef "us_1040" "Spouse65"

us1040L12final :: LineRef Dollars
us1040L12final = lineRef "us_1040" "L12Final"

us1040DeductionChoice :: LineRef Dollars
us1040DeductionChoice = lineRef "us_1040" "DeductionChoice"

us1040UsesItemized :: LineRef Dollars
us1040UsesItemized = lineRef "us_1040" "UsesItemized"

us1040L14 :: LineRef Dollars
us1040L14 = lineRef "us_1040" "L14"

us1040L15 :: LineRef Dollars
us1040L15 = lineRef "us_1040" "L15"

us1040L15PreQbi :: LineRef Dollars
us1040L15PreQbi = lineRef "us_1040" "L15_pre_qbi"

us1040L16 :: LineRef Dollars
us1040L16 = lineRef "us_1040" "L16"

us1040L18 :: LineRef Dollars
us1040L18 = lineRef "us_1040" "L18"

us1040L22 :: LineRef Dollars
us1040L22 = lineRef "us_1040" "L22"

us1040L27 :: LineRef Dollars
us1040L27 = lineRef "us_1040" "L27"

us1040L6b :: LineRef Dollars
us1040L6b = lineRef "us_1040" "L6b"

us1040L9 :: LineRef Dollars
us1040L9 = lineRef "us_1040" "L9"

us1040Qcgws4 :: LineRef Dollars
us1040Qcgws4 = lineRef "us_1040" "qcgws_4"

us1040Qcgws5 :: LineRef Dollars
us1040Qcgws5 = lineRef "us_1040" "qcgws_5"

us1040UsesScheduleDTaxWorksheet :: LineRef Dollars
us1040UsesScheduleDTaxWorksheet = lineRef "us_1040" "UsesScheduleDTaxWorksheet"

us1040Sdtw10 :: LineRef Dollars
us1040Sdtw10 = lineRef "us_1040" "sdtw_10"

us1040Sdtw13 :: LineRef Dollars
us1040Sdtw13 = lineRef "us_1040" "sdtw_13"

us1040Sdtw14 :: LineRef Dollars
us1040Sdtw14 = lineRef "us_1040" "sdtw_14"

us1040Sdtw21 :: LineRef Dollars
us1040Sdtw21 = lineRef "us_1040" "sdtw_21"

usForm2441L11 :: LineRef Dollars
usForm2441L11 = lineRef "us_form_2441" "L11"

usForm6251L11 :: LineRef Dollars
usForm6251L11 = lineRef "us_form_6251" "L11"

usForm8812L14 :: LineRef Dollars
usForm8812L14 = lineRef "us_form_8812" "L14"

usForm8812L27 :: LineRef Dollars
usForm8812L27 = lineRef "us_form_8812" "L27"

usForm8863L19 :: LineRef Dollars
usForm8863L19 = lineRef "us_form_8863" "L19"

usForm8863L9 :: LineRef Dollars
usForm8863L9 = lineRef "us_form_8863" "L9"

usForm8959L18 :: LineRef Dollars
usForm8959L18 = lineRef "us_form_8959" "L18"

usForm8960L17 :: LineRef Dollars
usForm8960L17 = lineRef "us_form_8960" "L17"

usForm8995L16 :: LineRef Dollars
usForm8995L16 = lineRef "us_form_8995" "L16"

usSchedule1L1 :: LineRef Dollars
usSchedule1L1 = lineRef "us_schedule_1" "L1"

usSchedule1L10 :: LineRef Dollars
usSchedule1L10 = lineRef "us_schedule_1" "L10"

usSchedule1L26 :: LineRef Dollars
usSchedule1L26 = lineRef "us_schedule_1" "L26"

usSchedule2L21 :: LineRef Dollars
usSchedule2L21 = lineRef "us_schedule_2" "L21"

usSchedule2L3 :: LineRef Dollars
usSchedule2L3 = lineRef "us_schedule_2" "L3"

usSchedule3L15 :: LineRef Dollars
usSchedule3L15 = lineRef "us_schedule_3" "L15"

usSchedule3L8 :: LineRef Dollars
usSchedule3L8 = lineRef "us_schedule_3" "L8"

usSchedule1AL37 :: LineRef Dollars
usSchedule1AL37 = lineRef "us_schedule_1a" "L37"

usSchedule1AL38 :: LineRef Dollars
usSchedule1AL38 = lineRef "us_schedule_1a" "L38"

usScheduleAL7 :: LineRef Dollars
usScheduleAL7 = lineRef "us_schedule_a" "L7"

usScheduleAL17 :: LineRef Dollars
usScheduleAL17 = lineRef "us_schedule_a" "L17"

usScheduleDL15 :: LineRef Dollars
usScheduleDL15 = lineRef "us_schedule_d" "L15"

usScheduleDL16 :: LineRef Dollars
usScheduleDL16 = lineRef "us_schedule_d" "L16"

usScheduleDL18 :: LineRef Dollars
usScheduleDL18 = lineRef "us_schedule_d" "L18"

usScheduleDL19 :: LineRef Dollars
usScheduleDL19 = lineRef "us_schedule_d" "L19"

usScheduleDL21 :: LineRef Dollars
usScheduleDL21 = lineRef "us_schedule_d" "L21"

usScheduleSeL10 :: LineRef Dollars
usScheduleSeL10 = lineRef "us_schedule_se" "L10"

usScheduleSeL11 :: LineRef Dollars
usScheduleSeL11 = lineRef "us_schedule_se" "L11"

usScheduleSeL4cTaxable :: LineRef Dollars
usScheduleSeL4cTaxable = lineRef "us_schedule_se" "L4c_taxable"

-- The spouse's Schedule SE on a joint return (2024 and 2025). Every reader
-- of a Schedule SE amount takes the return's combined figure.
usScheduleSeBL2, usScheduleSeBL3, usScheduleSeBL4cTaxable, usScheduleSeBL5, usScheduleSeBL10, usScheduleSeBL11 :: LineRef Dollars
usScheduleSeBL5 = lineRef "us_schedule_se_b" "L5"
usScheduleSeBL2 = lineRef "us_schedule_se_b" "L2"
usScheduleSeBL3 = lineRef "us_schedule_se_b" "L3"
usScheduleSeBL4cTaxable = lineRef "us_schedule_se_b" "L4c_taxable"
usScheduleSeBL10 = lineRef "us_schedule_se_b" "L10"
usScheduleSeBL11 = lineRef "us_schedule_se_b" "L11"

us1040L1z :: LineRef Dollars
us1040L1z = lineRef "us_1040" "L1z"

us1040L2a :: LineRef Dollars
us1040L2a = lineRef "us_1040" "L2a"

us1040L2b :: LineRef Dollars
us1040L2b = lineRef "us_1040" "L2b"

us1040L3b :: LineRef Dollars
us1040L3b = lineRef "us_1040" "L3b"

us1040L7 :: LineRef Dollars
us1040L7 = lineRef "us_1040" "L7"

usSchedule1L5 :: LineRef Dollars
usSchedule1L5 = lineRef "us_schedule_1" "L5"

usScheduleSeL3 :: LineRef Dollars
usScheduleSeL3 = lineRef "us_schedule_se" "L3"

usScheduleSeL2 :: LineRef Dollars
usScheduleSeL2 = lineRef "us_schedule_se" "L2"

usScheduleSeL5 :: LineRef Dollars
usScheduleSeL5 = lineRef "us_schedule_se" "L5"

us1040L1i :: LineRef Dollars
us1040L1i = lineRef "us_1040" "L1i"

usScheduleEicEarnedIncome :: LineRef Dollars
usScheduleEicEarnedIncome = lineRef "us_schedule_eic" "EARNED_INCOME"

usScheduleEicEitc :: LineRef Dollars
usScheduleEicEitc = lineRef "us_schedule_eic" "EITC"

us1040L4b :: LineRef Dollars
us1040L4b = lineRef "us_1040" "L4b"

us1040L5b :: LineRef Dollars
us1040L5b = lineRef "us_1040" "L5b"

usScheduleDL7 :: LineRef Dollars
usScheduleDL7 = lineRef "us_schedule_d" "L7"

us1040L3a :: LineRef Dollars
us1040L3a = lineRef "us_1040" "L3a"

usSchedule1L3 :: LineRef Dollars
usSchedule1L3 = lineRef "us_schedule_1" "L3"

usSchedule1L8z :: LineRef Dollars
usSchedule1L8z = lineRef "us_schedule_1" "L8z"

usSchedule1L6 :: LineRef Dollars
usSchedule1L6 = lineRef "us_schedule_1" "L6"

usSchedule1L8r :: LineRef Dollars
usSchedule1L8r = lineRef "us_schedule_1" "L8r"

usSchedule1L15 :: LineRef Dollars
usSchedule1L15 = lineRef "us_schedule_1" "L15"

usScheduleDL1a :: LineRef Dollars
usScheduleDL1a = lineRef "us_schedule_d" "L1a"

usScheduleDL8a :: LineRef Dollars
usScheduleDL8a = lineRef "us_schedule_d" "L8a"

usScheduleAL4 :: LineRef Dollars
usScheduleAL4 = lineRef "us_schedule_a" "L4"

-- | 2025 Schedule 1-A deductions Oregon allows again as subtractions
-- (Schedule OR-ASC codes 390, 391 and 392).
usSchedule1AL13 :: LineRef Dollars
usSchedule1AL13 = lineRef "us_schedule_1a" "L13"

usSchedule1AL21 :: LineRef Dollars
usSchedule1AL21 = lineRef "us_schedule_1a" "L21"

usSchedule1AL30 :: LineRef Dollars
usSchedule1AL30 = lineRef "us_schedule_1a" "L30"

-- | Schedule 1 lines 11-20, 23 and 25: the Social Security Benefits
-- Worksheet's line 6.
usSchedule1SocialSecurityAdjustments :: LineRef Dollars
usSchedule1SocialSecurityAdjustments = lineRef "us_schedule_1" "SSWorksheetAdjustments"

us1040L6a :: LineRef Dollars
us1040L6a = lineRef "us_1040" "L6a"

us1040LivedWithSpouse :: LineRef Dollars
us1040LivedWithSpouse = lineRef "us_1040" "LivedWithSpouse"

-- | Schedule R line 22, the credit for the elderly or the disabled.
usScheduleRL22 :: LineRef Dollars
usScheduleRL22 = lineRef "us_schedule_r" "L22"

usSchedule3L1 :: LineRef Dollars
usSchedule3L1 = lineRef "us_schedule_3" "L1"

usSchedule3L2 :: LineRef Dollars
usSchedule3L2 = lineRef "us_schedule_3" "L2"

us1040L4a :: LineRef Dollars
us1040L4a = lineRef "us_1040" "L4a"

us1040L5a :: LineRef Dollars
us1040L5a = lineRef "us_1040" "L5a"

usSchedule1L7 :: LineRef Dollars
usSchedule1L7 = lineRef "us_schedule_1" "L7"

usSchedule3L3 :: LineRef Dollars
usSchedule3L3 = lineRef "us_schedule_3" "L3"

usSchedule3L4 :: LineRef Dollars
usSchedule3L4 = lineRef "us_schedule_3" "L4"

usSchedule3L6d :: LineRef Dollars
usSchedule3L6d = lineRef "us_schedule_3" "L6d"

usSchedule3L6f :: LineRef Dollars
usSchedule3L6f = lineRef "us_schedule_3" "L6f"
