import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import {
  evaluateReturn,
  getCoverage,
  BrowserContractError,
  UnvalidatedJurisdictionError,
} from "@mmacpherson/tenforty";

globalThis.fetch = () => {
  throw new Error("Node evaluation must stay offline");
};
const wages = { year: 2025, state: "CA", w2_income: 100000 };
const [ca, federal, zero] = await Promise.all([
  evaluateReturn(wages),
  evaluateReturn({ year: 2025, w2_income: 100000 }),
  evaluateReturn({ year: 2024 }),
]);
assert.equal(ca.federal_total_tax, federal.total_tax);
assert.equal(ca.total_tax, ca.state_total_tax + federal.total_tax);
assert.equal(ca.total_tax_percent_of_federal_agi, ca.total_tax / 1000);
assert.equal(federal.state_tax_percent_of_federal_agi, null);
assert.equal(zero.total_tax_percent_of_federal_agi, null);
assert.ok(
  ca.assumptions.some(
    (a) => a.id === "federal.form_8959.line_1.w2_box_1_used_as_box_5",
  ),
);
assert.ok(ca.limitations.some((text) => text.includes("dependents")));
for (const year of [2024, 2025]) {
  // The browser cannot take a spouse's election or infer it from the federal one.
  for (const state of ["AZ", "CA", "MS", "NC", "NY", "OR"]) {
    const inputs = {
      year,
      state,
      filing_status: "married_separate",
      w2_income: 120000,
      standard_or_itemized: "Itemized",
    };
    await assert.rejects(
      evaluateReturn({ ...inputs, spouse_claims_itemized_deductions: true }),
      /Unsupported input: spouse_claims_itemized_deductions/,
    );
    if (state === "NC") {
      await assert.rejects(evaluateReturn(inputs), BrowserContractError);
      continue;
    }
    const result = await evaluateReturn(inputs);
    assert.ok(!result.assumptions.some((a) => a.id.endsWith(".zero_assumed")));
  }
  const va = { year, state: "VA", w2_income: 120000 };
  for (const election of ["Itemized", "Standard", "Auto"]) {
    const result = await evaluateReturn({ ...va, standard_or_itemized: election });
    const records = result.assumptions.filter(
      (a) => a.id === "va.itemized_deductions.zero_assumed",
    );
    assert.equal(records.length, election === "Itemized" ? 1 : 0);
  }
  await assert.rejects(
    evaluateReturn({ ...va, standard_or_itemized: "Itemized", itemized_deductions: 100 }),
    /state_facts.VA.itemized_deductions/,
  );
}
assert.equal(getCoverage(2025).jurisdictions.IN, undefined);
assert.ok(!getCoverage(2025).jurisdictions.OH.includes("married_joint"));
for (const year of [2026, "2026", "forms/us_tax_graph_2026.json"]) {
  const unavailable = {
    name: "BrowserContractError",
    message: `Expected year 2024 or 2025. Received ${JSON.stringify(year)}.`,
  };
  assert.throws(() => getCoverage(year), unavailable);
  await assert.rejects(evaluateReturn({ ...wages, year }), unavailable);
}
// Invalid objects must not get a chance to override the contract error.
const invalidYear = {
  toString() {
    throw new Error("unexpected conversion");
  },
};
assert.throws(() => getCoverage(invalidYear), BrowserContractError);
await assert.rejects(evaluateReturn({ year: invalidYear }), BrowserContractError);
for (const request of [
  {},
  { ...wages, year: "2025" },
  { ...wages, ordinary_dividends: "100" },
  { ...wages, qualified_dividends: undefined },
  { ...wages, num_dependents: 2 },
  { ...wages, constructor: 123 },
  { ...wages, w2_income: NaN },
  { ...wages, state: "OH", filing_status: "married_joint" },
  { ...wages, ordinary_dividends: 3, qualified_dividends: 5 },
  { ...wages, filing_status: "toString" },
  { ...wages, state: "IN" },
  { ...wages, state: "CA", incentive_stock_option_gains: 10000 },
])
  await assert.rejects(evaluateReturn(request), BrowserContractError);
assert.deepEqual(await evaluateReturn(wages), ca);

const contract = JSON.parse(await readFile("contract.json", "utf8"));
for (const c of contract.parity_cases) {
  const call = evaluateReturn({
    year: c.year,
    state: c.jurisdiction,
    filing_status: c.filing_status,
    ...c.inputs,
  });
  if (!contract.jurisdictions[c.jurisdiction].validated[c.year]) {
    await assert.rejects(call, UnvalidatedJurisdictionError);
    continue;
  }
  const result = await call;
  for (const [field, value] of Object.entries(c.expected)) {
    assert.equal(result[field], value, `${c.id} / ${field}`);
  }
  for (const id of c.expected_assumptions ?? [])
    assert.ok(result.assumptions.some((a) => a.id === id));
}
console.log(
  "Installed Node package passed offline checks and browser contract cases",
);
