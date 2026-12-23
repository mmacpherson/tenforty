import {
  evaluateReturn,
  getCoverage,
  type TaxEstimate,
} from "@mmacpherson/tenforty";
const result: TaxEstimate = await evaluateReturn({
  year: 2025,
  state: "CA",
  w2_income: 100000,
});
const percent: number | null = result.total_tax_percent_of_federal_agi;
getCoverage(2024).jurisdictions.CA?.includes("single");
// @ts-expect-error Unsupported years must be rejected by the declarations.
evaluateReturn({ year: 2026 });
// @ts-expect-error Unknown inputs must not be silently ignored.
evaluateReturn({ year: 2024, num_dependents: 2 });
