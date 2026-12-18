module TablesIN2025
  ( inTaxRate2025,
    inPersonalExemption2025,
    inAgeExemption2025,
    inSeniorExemption2025,
    inAdditionalChildExemption2025,
    inSeniorAgiLimit2025,
    inSeniorAgiLimitSeparate2025,
    inCountyRateMillionths2025,
  )
where

import TenForty.Types

-- | 2025 Indiana State flat tax rate
-- Source: Indiana Department of Revenue - Rates Fees & Penalties
-- https://www.in.gov/dor/resources/tax-rates-and-reports/rates-fees-and-penalties/
-- Indiana uses a flat 3.00% tax rate on adjusted gross income for tax year 2025.
-- Rate decreased from 3.05% in 2024 to 3.00% in 2025.
inTaxRate2025 :: Rational
inTaxRate2025 = 0.03

-- | 2025 Indiana personal exemption amount
-- Source: Indiana Form IT-40 Instructions (2025)
-- https://forms.in.gov/Download.aspx?id=16915
-- Personal exemption remains at $1,000 per exemption (personal, spouse, and each dependent).
-- Additional exemptions of $1,500 are available for qualifying dependent children.
-- Value unchanged from 2024.
-- Schedule 3 line 1: this amount for each filer; $2,000 on a joint return.
inPersonalExemption2025 :: Amount Dollars
inPersonalExemption2025 = 1000

-- | Schedule 3 lines 4 and 5: each of filer and spouse (joint return) aged 65+
-- adds the age amount, plus the senior amount when IT-40 line 1 is under the
-- limit (https://forms.in.gov/Download.aspx?id=16936).
inAgeExemption2025, inSeniorExemption2025, inSeniorAgiLimit2025, inSeniorAgiLimitSeparate2025 :: Amount Dollars
inAgeExemption2025 = 1000
inSeniorExemption2025 = 500
inSeniorAgiLimit2025 = 40000
inSeniorAgiLimitSeparate2025 = 20000

-- | Schedule 3 line 3, per qualifying child; Box F doubles it the first year.
inAdditionalChildExemption2025 :: Amount Dollars
inAdditionalChildExemption2025 = 1500

-- | 2025 Schedule CT-40 county tax rates, by the two-digit county code, in
-- millionths: the "2025 Indiana County Income Tax Rates and County Codes"
-- chart on the back of Schedule CT-40 (https://forms.in.gov/Download.aspx?id=16902, SHA-256 06a3ba4746ea8d96...),
-- transcribed row by row. Millionths keep line 3 exact: every rate on the
-- chart has at most six decimal places.
inCountyRateMillionths2025 :: [(Integer, Integer)]
inCountyRateMillionths2025 =
  [ (1, 16000), -- Adams .016
    (2, 15900), -- Allen .0159
    (3, 17500), -- Bartholomew .0175
    (4, 17900), -- Benton .0179
    (5, 25000), -- Blackford .025
    (6, 17000), -- Boone .017
    (7, 25234), -- Brown .025234
    (8, 22733), -- Carroll .022733
    (9, 29500), -- Cass .0295
    (10, 20000), -- Clark .02
    (11, 23500), -- Clay .0235
    (12, 26500), -- Clinton .0265
    (13, 16500), -- Crawford .0165
    (14, 15000), -- Daviess .015
    (15, 14000), -- Dearborn .014
    (16, 24500), -- Decatur .0245
    (17, 21300), -- DeKalb .0213
    (18, 15000), -- Delaware .015
    (19, 12000), -- Dubois .012
    (20, 20000), -- Elkhart .02
    (21, 28200), -- Fayette .0282
    (22, 18900), -- Floyd .0189
    (23, 21000), -- Fountain .021
    (24, 17000), -- Franklin .017
    (25, 28800), -- Fulton .0288
    (26, 13000), -- Gibson .013
    (27, 25500), -- Grant .0255
    (28, 21500), -- Greene .0215
    (29, 11000), -- Hamilton .011
    (30, 19400), -- Hancock .0194
    (31, 10000), -- Harrison .01
    (32, 17000), -- Hendricks .017
    (33, 20200), -- Henry .0202
    (34, 19500), -- Howard .0195
    (35, 19500), -- Huntington .0195
    (36, 21000), -- Jackson .021
    (37, 28640), -- Jasper .02864
    (38, 25000), -- Jay .025
    (39, 10300), -- Jefferson .0103
    (40, 25000), -- Jennings .025
    (41, 14000), -- Johnson .014
    (42, 17000), -- Knox .017
    (43, 10000), -- Kosciusko .01
    (44, 16500), -- LaGrange .0165
    (45, 15000), -- Lake .015
    (46, 14500), -- LaPorte .0145
    (47, 17500), -- Lawrence .0175
    (48, 22500), -- Madison .0225
    (49, 20200), -- Marion .0202
    (50, 12500), -- Marshall .0125
    (51, 25000), -- Martin .025
    (52, 25400), -- Miami .0254
    (53, 21400), -- Monroe .0214
    (54, 26500), -- Montgomery .0265
    (55, 27200), -- Morgan .0272
    (56, 10000), -- Newton .01
    (57, 17500), -- Noble .0175
    (58, 20000), -- Ohio .02
    (59, 17500), -- Orange .0175
    (60, 25000), -- Owen .025
    (61, 26500), -- Parke .0265
    (62, 14000), -- Perry .014
    (63, 12000), -- Pike .012
    (64, 5000), -- Porter .005
    (65, 14500), -- Posey .0145
    (66, 28500), -- Pulaski .0285
    (67, 23000), -- Putnam .023
    (68, 30000), -- Randolph .03
    (69, 23800), -- Ripley .0238
    (70, 21500), -- Rush .0215
    (71, 17500), -- St. joseph .0175
    (72, 21600), -- Scott .0216
    (73, 16000), -- Shelby .016
    (74, 8000), -- Spencer .008
    (75, 17100), -- Starke .0171
    (76, 19900), -- Steuben .0199
    (77, 17000), -- Sullivan .017
    (78, 14500), -- Switzerland .0145
    (79, 12800), -- Tippecanoe .0128
    (80, 26000), -- Tipton .026
    (81, 20000), -- Union .02
    (82, 12500), -- Vanderburgh .0125
    (83, 15000), -- Vermillion .015
    (84, 20000), -- Vigo .02
    (85, 29000), -- Wabash .029
    (86, 21200), -- Warren .0212
    (87, 10000), -- Warrick .01
    (88, 20000), -- Washington .02
    (89, 12500), -- Wayne .0125
    (90, 21000), -- Wells .021
    (91, 23200), -- White .0232
    (92, 16829) -- Whitley .016829
  ]
