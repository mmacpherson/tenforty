module Tables2025
  ( -- * Federal Income Tax Brackets
    federalBrackets2025,
    federalBracketsTable2025,

    -- * Standard Deduction
    standardDeduction2025,
    additionalStdDedPerBox2025,
    dependentStdDedAddOn2025,
    dependentStdDedMinimum2025,

    -- * Schedule A State and Local Tax Deduction Worksheet
    saltLimitationAmount2025,
    saltFloor2025,
    saltThreshold2025,
    saltPhaseDownRate2025,

    -- * Schedule 1-A
    tipsCap2025,
    overtimeCap2025,
    tipsOvertimeThreshold2025,
    tipsOvertimeStepReduction2025,
    carLoanInterestCap2025,
    carLoanThreshold2025,
    carLoanStepReduction2025,
    seniorDeductionAmount2025,
    seniorThreshold2025,
    seniorPhaseOutRate2025,

    -- * Qualified Dividends / Long-Term Capital Gains
    qualifiedDividend0PctMax2025,
    qualifiedDividend15PctMax2025,
    scheduleDTaxWorksheetOrdinaryCap2025,

    -- * AMT Exemptions and Thresholds
    amtExemption2025,
    amtPhaseOutThreshold2025,
    amtRate1Threshold2025,
    amtMfsIncreaseThreshold2025,
    amtMfsIncreaseCap2025,

    -- * Self-Employment Tax
    ssWageBase2025,
    seTaxRate2025,
    seMedicareRate2025,
    seNetEarningsRate2025,

    -- * Child Tax Credit
    ctcPerChild2025,
    ctcOtherDependent2025,
    ctcThreshold2025,
    ctcPhaseOutRate2025,
    actcPerChild2025,
    actcEarnedIncomeThreshold2025,
    actcEarnedIncomeRate2025,

    -- * QBI Deduction (Form 8995)
    qbiDeductionRate2025,
    qbiThreshold2025,
    qbiPhaseInRange2025,

    -- * Education Credits (Form 8863)
    aotcMaxCredit2025,
    aotcRefundableRate2025,
    aotcThreshold2025,
    aotcPhaseOutRange2025,
    llcMaxCredit2025,
    llcExpenseLimit2025,
    llcRate2025,
    llcThreshold2025,
    llcPhaseOutRange2025,

    -- * Dependent Care Credit (Form 2441)
    dependentCareLimit1Person2025,
    dependentCareLimit2Plus2025,
    dependentCareMaxPercent2025,
    dependentCareMinPercent2025,
    dependentCareAGIStep2025,
    dependentCarePercentStep2025,
    dependentCareAGIFloor2025,

    -- * Other Thresholds
    niitThreshold2025,
    additionalMedicareThreshold2025,

    -- * Earned Income Tax Credit (EITC)
    eitcPhaseInEnds0QC2025,
    eitcPhaseInEnds1QC2025,
    eitcPhaseInEnds2PlusQC2025,
    eitcPhaseInRate0QC2025,
    eitcPhaseInRate1QC2025,
    eitcPhaseInRate2QC2025,
    eitcPhaseInRate3PlusQC2025,
    eitcPhaseOutRate0QC2025,
    eitcPhaseOutRate1QC2025,
    eitcPhaseOutRate2PlusQC2025,
    eitcPhaseOutThreshold0QC2025,
    eitcPhaseOutThreshold1PlusQC2025,
    eitcInvestmentIncomeLimit2025,
    eitcMaxCredit0QC2025,
    eitcMaxCredit1QC2025,
    eitcMaxCredit2QC2025,
    eitcMaxCredit3PlusQC2025,
    eitcCompletedPhaseOut0QC2025,
    eitcCompletedPhaseOut1QC2025,
    eitcCompletedPhaseOut2QC2025,
    eitcCompletedPhaseOut3PlusQC2025,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import TenForty.Table
import TenForty.Types

federalBrackets2025 :: NonEmpty Bracket
federalBrackets2025 =
  Bracket (byStatus 11925 23850 11925 17000 23850) 0.10
    :| [ Bracket (byStatus 48475 96950 48475 64850 96950) 0.12,
         Bracket (byStatus 103350 206700 103350 103350 206700) 0.22,
         Bracket (byStatus 197300 394600 197300 197300 394600) 0.24,
         Bracket (byStatus 250525 501050 250525 250500 501050) 0.32,
         Bracket (byStatus 626350 751600 375800 626350 751600) 0.35,
         TopBracket 0.37
       ]

federalBracketsTable2025 :: Table
federalBracketsTable2025 =
  case mkBracketTable federalBrackets2025 of
    Right bt -> TableBracket "federal_brackets_2025" bt
    Left err -> error $ "Invalid federal brackets: " ++ err

standardDeduction2025 :: ByStatus (Amount Dollars)
standardDeduction2025 = byStatus 15750 31500 15750 23625 31500

-- | Additional standard deduction per box checked for age 65 or older,
-- unmarried ($2,000) or married / qualifying surviving spouse ($1,600): the
-- 2025 Instructions for Form 1040, PDF p.35 age-65/blind chart, less the
-- basic amounts above (Single 17,750 - 15,750; MFJ 34,700 - 31,500 for two
-- boxes). Order: Single, MFJ, MFS, HoH, QW
additionalStdDedPerBox2025 :: ByStatus (Amount Dollars)
additionalStdDedPerBox2025 = byStatus 2000 1600 1600 2000 1600

-- | Standard Deduction Worksheet for Dependents, 2025 Instructions for Form
-- 1040, PDF p.35, line 2: "Is your earned income more than $900? Yes. Add

-- $450 to your earned income. No. Enter $1,350." The two branches meet
-- ($900 + $450 = $1,350), so line 2 is the larger of earned income
-- plus $450 and $1,350.

dependentStdDedAddOn2025 :: Amount Dollars
dependentStdDedAddOn2025 = 450

dependentStdDedMinimum2025 :: Amount Dollars
dependentStdDedMinimum2025 = 1350

-- | State and Local Tax Deduction Worksheet, 2025 Instructions for Schedule A,
-- PDF p.7. Line 1 is $40,000 for every status, MFS included; line 5 is the
-- MAGI threshold ($250,000 MFS); line 7 is 30% of the excess; line 9 floors
-- at $10,000; line 10 halves line 9 for MFS, which is where the flat
-- 20,000 MFS cap on Schedule A line 5e comes from at or below the threshold.
saltLimitationAmount2025 :: Amount Dollars
saltLimitationAmount2025 = 40000

saltFloor2025 :: Amount Dollars
saltFloor2025 = 10000

saltThreshold2025 :: ByStatus (Amount Dollars)
saltThreshold2025 = byStatus 500000 500000 250000 500000 500000

saltPhaseDownRate2025 :: Amount Rate
saltPhaseDownRate2025 = 0.30

-- | Schedule 1-A (2025) Part II line 7 and Part III line 15: $25,000 of tips
-- for every status; overtime $12,500 ($25,000 MFJ). Married filing
-- separately may not claim either (2025 Instructions for Form 1040, pp.101
-- and 106), so its cap is zero. Order: Single, MFJ, MFS, HoH, QW
tipsCap2025 :: ByStatus (Amount Dollars)
tipsCap2025 = byStatus 25000 25000 0 25000 25000

overtimeCap2025 :: ByStatus (Amount Dollars)
overtimeCap2025 = byStatus 12500 25000 0 12500 12500

-- | Schedule 1-A lines 9 and 17: $150,000 ($300,000 MFJ).
tipsOvertimeThreshold2025 :: ByStatus (Amount Dollars)
tipsOvertimeThreshold2025 = byStatus 150000 300000 150000 150000 150000

-- | Schedule 1-A lines 12 and 20: $100 per whole $1,000 of excess MAGI.
tipsOvertimeStepReduction2025 :: Amount Dollars
tipsOvertimeStepReduction2025 = 100

-- | Schedule 1-A Part IV line 24: $10,000 for every status, MFS included.
carLoanInterestCap2025 :: Amount Dollars
carLoanInterestCap2025 = 10000

-- | Schedule 1-A line 26: $200,000 MFJ; $100,000 for every other status.
carLoanThreshold2025 :: ByStatus (Amount Dollars)
carLoanThreshold2025 = byStatus 100000 200000 100000 100000 100000

-- | Schedule 1-A line 29: $200 per $1,000 of excess MAGI, or part of $1,000.
carLoanStepReduction2025 :: Amount Dollars
carLoanStepReduction2025 = 200

-- | Schedule 1-A Part V: $6,000 per qualifying person (line 35), reduced by
-- 6% (line 34) of MAGI over $75,000 ($150,000 MFJ, line 32). Married filing
-- separately may not claim it (2025 Instructions for Form 1040, p.110).
seniorDeductionAmount2025 :: ByStatus (Amount Dollars)
seniorDeductionAmount2025 = byStatus 6000 6000 0 6000 6000

seniorThreshold2025 :: ByStatus (Amount Dollars)
seniorThreshold2025 = byStatus 75000 150000 75000 75000 75000

seniorPhaseOutRate2025 :: Amount Rate
seniorPhaseOutRate2025 = 0.06

-- Qualified Dividends and Capital Gain Tax Worksheet, lines 6 and 13: the
-- maximum taxable income taxed at the 0% and 15% preferential rates. Above the
-- 15% ceiling the rate is 20%. (Rev. Proc. 2024-40.) These are the single
-- source for the worksheet's breakpoints in US1040_2025.
qualifiedDividend0PctMax2025 :: ByStatus (Amount Dollars)
qualifiedDividend0PctMax2025 = byStatus 48350 96700 48350 64750 96700

qualifiedDividend15PctMax2025 :: ByStatus (Amount Dollars)
qualifiedDividend15PctMax2025 = byStatus 533400 600050 300000 566700 600050

-- | Schedule D Tax Worksheet line 19: "Enter the smaller of line 1 or" this
-- amount (2025 Instructions for Schedule D, p.15), the top of the 24% bracket.
-- It caps the part of 28% rate and unrecaptured section 1250 gain taxed at
-- ordinary rates. Order: Single, MFJ, MFS, HoH, QW
scheduleDTaxWorksheetOrdinaryCap2025 :: ByStatus (Amount Dollars)
scheduleDTaxWorksheetOrdinaryCap2025 = byStatus 197300 394600 197300 197300 394600

amtExemption2025 :: ByStatus (Amount Dollars)
amtExemption2025 = byStatus 88100 137000 68500 88100 137000

amtPhaseOutThreshold2025 :: ByStatus (Amount Dollars)
amtPhaseOutThreshold2025 = byStatus 626350 1252700 626350 626350 1252700

niitThreshold2025 :: ByStatus (Amount Dollars)
niitThreshold2025 = byStatus 200000 250000 125000 200000 250000

additionalMedicareThreshold2025 :: ByStatus (Amount Dollars)
additionalMedicareThreshold2025 = byStatus 200000 250000 125000 200000 200000

-- | 2025 AMT 26%/28% rate threshold (above this, 28% applies)
-- Order: Single, MFJ, MFS, HoH, QW
amtRate1Threshold2025 :: ByStatus (Amount Dollars)
amtRate1Threshold2025 = byStatus 239100 239100 119550 239100 239100

-- | Form 6251 line 4 special increase for married filing separately. The
-- threshold is the point where the MFS exemption is fully phased out.
amtMfsIncreaseThreshold2025 :: Amount Dollars
amtMfsIncreaseThreshold2025 =
  forStatus amtPhaseOutThreshold2025 MarriedSeparate
    + 4 * forStatus amtExemption2025 MarriedSeparate

amtMfsIncreaseCap2025 :: Amount Dollars
amtMfsIncreaseCap2025 = forStatus amtExemption2025 MarriedSeparate

-- | 2025 Social Security wage base
ssWageBase2025 :: Amount Dollars
ssWageBase2025 = 176100

-- | Self-employment tax rate (Social Security portion: 12.4%)
seTaxRate2025 :: Amount Rate
seTaxRate2025 = 0.124

-- | Self-employment Medicare rate (2.9%)
seMedicareRate2025 :: Amount Rate
seMedicareRate2025 = 0.029

-- | Net earnings rate (92.35% - employer-equivalent adjustment)
seNetEarningsRate2025 :: Amount Rate
seNetEarningsRate2025 = 0.9235

-- | 2025 Child Tax Credit per qualifying child (OBBBA; 2025 Schedule 8812 line 5)
ctcPerChild2025 :: Amount Dollars
ctcPerChild2025 = 2200

-- | 2025 Credit for other dependents
ctcOtherDependent2025 :: Amount Dollars
ctcOtherDependent2025 = 500

-- | 2025 CTC phase-out threshold (Schedule 8812 line 9: $400,000 if married
-- filing jointly, $200,000 for all other filing statuses, QSS included)
-- Order: Single, MFJ, MFS, HoH, QW
ctcThreshold2025 :: ByStatus (Amount Dollars)
ctcThreshold2025 = byStatus 200000 400000 200000 200000 200000

-- | CTC phase-out rate ($50 per $1,000 over threshold)
ctcPhaseOutRate2025 :: Amount Rate
ctcPhaseOutRate2025 = 0.05

-- | 2025 Additional Child Tax Credit maximum per child
actcPerChild2025 :: Amount Dollars
actcPerChild2025 = 1700

-- | ACTC earned income threshold
actcEarnedIncomeThreshold2025 :: Amount Dollars
actcEarnedIncomeThreshold2025 = 2500

-- | ACTC earned income rate (15%)
actcEarnedIncomeRate2025 :: Amount Rate
actcEarnedIncomeRate2025 = 0.15

-- | QBI deduction rate (20%)
qbiDeductionRate2025 :: Amount Rate
qbiDeductionRate2025 = 0.20

-- | 2025 QBI simplified method threshold (above this, use Form 8995-A)
-- Order: Single, MFJ, MFS, HoH, QW
qbiThreshold2025 :: ByStatus (Amount Dollars)
qbiThreshold2025 = byStatus 197300 394600 197300 197300 197300

-- | 2025 Form 8995-A W-2 wage/UBIA and SSTB phase-in range
-- Order: Single, MFJ, MFS, HoH, QW
qbiPhaseInRange2025 :: ByStatus (Amount Dollars)
qbiPhaseInRange2025 = byStatus 50000 100000 50000 50000 50000

-- | 2025 AOTC maximum credit per student
aotcMaxCredit2025 :: Amount Dollars
aotcMaxCredit2025 = 2500

-- | AOTC refundable portion rate (40%)
aotcRefundableRate2025 :: Amount Rate
aotcRefundableRate2025 = 0.40

-- | 2025 AOTC phase-out threshold (start)
-- Order: Single, MFJ, MFS, HoH, QW (MFS = 0, not eligible)
aotcThreshold2025 :: ByStatus (Amount Dollars)
aotcThreshold2025 = byStatus 80000 160000 0 80000 160000

-- | 2025 AOTC phase-out range (threshold to full phase-out)
aotcPhaseOutRange2025 :: Amount Dollars
aotcPhaseOutRange2025 = 10000

-- | 2025 LLC maximum credit
llcMaxCredit2025 :: Amount Dollars
llcMaxCredit2025 = 2000

-- | LLC qualified expense limit
llcExpenseLimit2025 :: Amount Dollars
llcExpenseLimit2025 = 10000

-- | LLC rate (20%)
llcRate2025 :: Amount Rate
llcRate2025 = 0.20

-- | 2025 LLC phase-out threshold (start)
-- Order: Single, MFJ, MFS, HoH, QW (MFS = 0, not eligible)
llcThreshold2025 :: ByStatus (Amount Dollars)
llcThreshold2025 = byStatus 80000 160000 0 80000 160000

-- | 2025 LLC phase-out range
llcPhaseOutRange2025 :: Amount Dollars
llcPhaseOutRange2025 = 10000

-- | 2025 Dependent care expense limit (1 person)
dependentCareLimit1Person2025 :: Amount Dollars
dependentCareLimit1Person2025 = 3000

-- | 2025 Dependent care expense limit (2+ persons)
dependentCareLimit2Plus2025 :: Amount Dollars
dependentCareLimit2Plus2025 = 6000

-- | Dependent care credit maximum percentage (35%)
dependentCareMaxPercent2025 :: Amount Rate
dependentCareMaxPercent2025 = 0.35

-- | Dependent care credit minimum percentage (20%)
dependentCareMinPercent2025 :: Amount Rate
dependentCareMinPercent2025 = 0.20

-- | AGI step for reducing credit percentage ($2,000)
dependentCareAGIStep2025 :: Amount Dollars
dependentCareAGIStep2025 = 2000

-- | Percentage reduction per AGI step (1%)
dependentCarePercentStep2025 :: Amount Rate
dependentCarePercentStep2025 = 0.01

-- | AGI floor where maximum percentage starts ($15,000)
dependentCareAGIFloor2025 :: Amount Dollars
dependentCareAGIFloor2025 = 15000

-- | 2025 EITC phase-in ends (earned income for max credit)
-- Values inflation-adjusted from 2024
eitcPhaseInEnds0QC2025 :: Amount Dollars
eitcPhaseInEnds0QC2025 = 8490

eitcPhaseInEnds1QC2025 :: Amount Dollars
eitcPhaseInEnds1QC2025 = 12730

eitcPhaseInEnds2PlusQC2025 :: Amount Dollars
eitcPhaseInEnds2PlusQC2025 = 17880

-- | 2025 EITC phase-in rates (statutory, unchanged)
eitcPhaseInRate0QC2025 :: Amount Rate
eitcPhaseInRate0QC2025 = 0.0765

eitcPhaseInRate1QC2025 :: Amount Rate
eitcPhaseInRate1QC2025 = 0.34

eitcPhaseInRate2QC2025 :: Amount Rate
eitcPhaseInRate2QC2025 = 0.40

eitcPhaseInRate3PlusQC2025 :: Amount Rate
eitcPhaseInRate3PlusQC2025 = 0.45

-- | 2025 EITC phase-out rates (statutory, unchanged)
eitcPhaseOutRate0QC2025 :: Amount Rate
eitcPhaseOutRate0QC2025 = 0.0765

eitcPhaseOutRate1QC2025 :: Amount Rate
eitcPhaseOutRate1QC2025 = 0.1598

eitcPhaseOutRate2PlusQC2025 :: Amount Rate
eitcPhaseOutRate2PlusQC2025 = 0.2106

-- | 2025 EITC phase-out thresholds
-- Order: Single, MFJ, MFS, HoH, QW
eitcPhaseOutThreshold0QC2025 :: ByStatus (Amount Dollars)
eitcPhaseOutThreshold0QC2025 = byStatus 10620 17730 10620 10620 10620

eitcPhaseOutThreshold1PlusQC2025 :: ByStatus (Amount Dollars)
eitcPhaseOutThreshold1PlusQC2025 = byStatus 23350 30470 23350 23350 23350

-- | 2025 EITC investment income limit
eitcInvestmentIncomeLimit2025 :: Amount Dollars
eitcInvestmentIncomeLimit2025 = 11950

-- | 2025 EITC maximum credit amounts
eitcMaxCredit0QC2025 :: Amount Dollars
eitcMaxCredit0QC2025 = 649

eitcMaxCredit1QC2025 :: Amount Dollars
eitcMaxCredit1QC2025 = 4328

eitcMaxCredit2QC2025 :: Amount Dollars
eitcMaxCredit2QC2025 = 7152

eitcMaxCredit3PlusQC2025 :: Amount Dollars
eitcMaxCredit3PlusQC2025 = 8046

-- | 2025 EITC completed phase-out amounts: AGI and earned income must each be
-- less than these (Pub 596 (2025) Rule 1, p. 4; 2025 Form 1040 instructions, line 27a Step 1, p. 40). The
-- married-filing-separately and qualifying-surviving-spouse entries use the
-- single column, as the EIC Table does (MFS is otherwise ineligible).
eitcCompletedPhaseOut0QC2025 :: ByStatus (Amount Dollars)
eitcCompletedPhaseOut0QC2025 = byStatus 19104 26214 19104 19104 19104

eitcCompletedPhaseOut1QC2025 :: ByStatus (Amount Dollars)
eitcCompletedPhaseOut1QC2025 = byStatus 50434 57554 50434 50434 50434

eitcCompletedPhaseOut2QC2025 :: ByStatus (Amount Dollars)
eitcCompletedPhaseOut2QC2025 = byStatus 57310 64430 57310 57310 57310

eitcCompletedPhaseOut3PlusQC2025 :: ByStatus (Amount Dollars)
eitcCompletedPhaseOut3PlusQC2025 = byStatus 61555 68675 61555 61555 61555
