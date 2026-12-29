# Indiana 2026 itemizing and business income

Independent derivation aqx-2026-state-in-itemizers, retrieved 2026-12-28.
The source file preserves the 221 inputs and all alternative calculations.
Verification included 103 hand checks and 14 published examples.

* [IT-40](https://forms.in.gov/Download.aspx?id=17294), lines 1-26 and
  [booklet](https://forms.in.gov/Download.aspx?id=17336), pages 5, 12-13,
  16, 26 and 30. Start with federal AGI rounded to whole dollars. Subtract
  eligible housing deductions and personal and dependent exemptions before
  multiplying positive taxable income by 2.95%. The federal deduction election
  does not change AGI. State income tax expensed in Schedule C and federal
  bonus depreciation can require Schedule 1 additions. Both refuse here.
* [CT-40](https://forms.in.gov/Download.aspx?id=17279), lines 1-7, and
  booklet pages 51-53. Assign wages to each spouse. Use either the owner or
  equal shares for net business income after half SE tax, rental income and
  prizes. Split joint housing deductions equally. Apply whole exemption units
  and the elected negative-column offset before rounding each column to the
  nearest dollar, halves away from zero. Round each county tax separately.
  The columns can sum to a dollar more or less than line 7 of IT-40.
* The 62 federal Schedule A cases and 14 federal Worksheet B cases identify
  provisional cells in `prov_columns`. These check wiring only. IT-40 lines
  1-11 and the county columns have final sources throughout. Cash gifts in
  the itemizing wage cases enter after the individual Schedule A floor.
  Federal 12f and the classification of prizes within Schedule 1 are outside
  this comparison. The prize contributes to AGI as non-earned income.
