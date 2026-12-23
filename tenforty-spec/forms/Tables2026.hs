-- | TY2026 ordinary federal income tax rate schedule.
--
-- Primary sources:
--   - IRS Publication 1040 (2026), Tax and Earned Income Credit Tables,
--     pp. 14-15 (2026 Tax Computation Worksheet, Sections A-D;
--     https://www.irs.gov/pub/irs-pdf/p1040.pdf#page=14 and #page=15;
--     SHA-256 c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9).
--   - IRS Rev. Proc. 2025-32 (2026 inflation-adjusted rate schedule brackets;
--     https://www.irs.gov/pub/irs-drop/rp-25-32.pdf).
--
-- Note: For 2026, the Married Filing Jointly / Qualifying Surviving Spouse 12%
-- bracket extends to $100,800, straddling the $100,000 Tax Table / Tax
-- Computation Worksheet seam (Section B first row: $100,000-$100,800 at 12%
-- less $496.00).
module Tables2026
  ( -- * Federal Income Tax Brackets
    federalBrackets2026,
    federalBracketsTable2026,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import TenForty.Table
import TenForty.Types

-- | 2026 ordinary federal income tax brackets.
-- Order: Single, MFJ, MFS, HoH, QW.
federalBrackets2026 :: NonEmpty Bracket
federalBrackets2026 =
  Bracket (byStatus 12400 24800 12400 17700 24800) 0.10
    :| [ Bracket (byStatus 50400 100800 50400 67450 100800) 0.12,
         Bracket (byStatus 105700 211400 105700 105700 211400) 0.22,
         Bracket (byStatus 201775 403550 201775 201750 403550) 0.24,
         Bracket (byStatus 256225 512450 256225 256200 512450) 0.32,
         Bracket (byStatus 640600 768700 384350 640600 768700) 0.35,
         TopBracket 0.37
       ]

federalBracketsTable2026 :: Table
federalBracketsTable2026 =
  case mkBracketTable federalBrackets2026 of
    Right bt -> TableBracket "federal_brackets_2026" bt
    Left err -> error $ "Invalid federal brackets: " ++ err
