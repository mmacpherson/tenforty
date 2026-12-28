import assert from "node:assert/strict";
import { readFile, readdir } from "node:fs/promises";
import path from "node:path";
import { pathToFileURL } from "node:url";

const siteDirectory = path.resolve(process.argv[2] ?? "target/pages");
const modulePath = path.join(siteDirectory, "pkg", "graphlib.js");
const wasmPath = path.join(siteDirectory, "pkg", "graphlib_bg.wasm");
const contractModulePath = path.join(siteDirectory, "browser_contract.js");
const calculatorModulePath = path.join(siteDirectory, "calculator.js");
const contractPath = path.join(siteDirectory, "browser_contract.json");
const graphlib = await import(pathToFileURL(modulePath));
const {
  BrowserContractError,
  BrowserTaxRuntime,
  isValidatedJurisdiction,
  loadVerifiedGraph,
  validateBrowserContract,
  verifyGraphArtifact,
} = await import(pathToFileURL(contractModulePath));
const {
  INPUT_GROUPS,
  SENSITIVITY_INPUTS,
  analyzeScenario,
  calculateScenario,
  parseScenario,
  scenarioFromParityCase,
  serializeScenario,
  sweepScenario,
} = await import(pathToFileURL(calculatorModulePath));
await graphlib.default({ module_or_path: await readFile(wasmPath) });
const contract = JSON.parse(await readFile(contractPath, "utf8"));
const visibleInputs = Object.values(INPUT_GROUPS).flat();

assert.deepEqual(
  new Set(visibleInputs),
  new Set(Object.keys(contract.inputs)),
  "calculator must expose every contracted browser input",
);
assert.equal(
  visibleInputs.length,
  new Set(visibleInputs).size,
  "calculator must expose each browser input exactly once",
);
assert.equal(
  SENSITIVITY_INPUTS.qualified_dividends.reclassification,
  true,
  "qualified-dividend sensitivity must be labeled as a reclassification",
);
assert.match(
  SENSITIVITY_INPUTS.qualified_dividends.action,
  /^Reclassify /,
  "qualified-dividend copy must not describe a new dollar of income",
);

assert.deepEqual(contract.supported_years, [2024, 2025]);
assert.deepEqual(
  (await readdir(path.join(siteDirectory, "forms"))).sort(),
  contract.supported_years.flatMap((year) => [
    `us_tax_graph_${year}.json`,
    `us_tax_graph_${year}.manifest.json`,
  ]),
);
for (const year of [2026, "2026"]) {
  assert.equal(isValidatedJurisdiction(contract, "US", year), false);
  assert.throws(() => parseScenario(contract, `?year=${year}`), /Unsupported tax year: 2026/);
  assert.throws(
    () => new BrowserTaxRuntime(graphlib, null, contract, {
      year, filingStatus: "single", jurisdiction: "US", allowUnvalidated: true,
    }),
    /Unsupported tax year: 2026/,
  );
}
const originalFetch = globalThis.fetch;
try {
  // A successful response alone never authorizes the year.
  globalThis.fetch = async () => new Response('{"meta":{"year":2026},"year":2026}');
  await assert.rejects(loadVerifiedGraph(contract, 2026), /2026 graph\/manifest identity/);
} finally {
  globalThis.fetch = originalFetch;
}

const graphs = new Map();

for (const year of contract.supported_years) {
  const graphPath = path.join(
    siteDirectory,
    "forms",
    `us_tax_graph_${year}.json`,
  );
  const graphBytes = await readFile(graphPath);
  const manifestBytes = await readFile(graphPath.replace(/\.json$/, ".manifest.json"));
  const manifest = JSON.parse(manifestBytes);
  const graphJson = await verifyGraphArtifact(contract, year, graphBytes, manifestBytes);
  await assert.rejects(
    verifyGraphArtifact(contract, year, Buffer.concat([graphBytes, Buffer.from("\n")]), manifestBytes),
    /graph\/manifest identity/,
  );
  for (const modified of [
    { ...manifest, year: year + 1 },
    { ...manifest, schema_version: 1 },
    { ...manifest, forms: [] },
  ]) {
    await assert.rejects(
      verifyGraphArtifact(contract, year, graphBytes, Buffer.from(JSON.stringify(modified))),
      /graph\/manifest identity/,
    );
  }
  const fetchOriginal = globalThis.fetch;
  try {
    globalThis.fetch = async (url) => {
      const asset = path.join(siteDirectory, url);
      return new Response(await readFile(asset));
    };
    assert.equal(await loadVerifiedGraph(contract, year), graphJson);
    globalThis.fetch = async (url) =>
      url.endsWith(".manifest.json")
        ? new Response(null, { status: 404 })
        : new Response(graphBytes);
    await assert.rejects(loadVerifiedGraph(contract, year), /graph artifact \(404\)/);
  } finally {
    globalThis.fetch = fetchOriginal;
  }
  const graph = graphlib.Graph.fromJson(graphJson);
  validateBrowserContract(contract, graph, year);
  graphs.set(year, graph);
}

// Exercise the low-level browser runtime separately from the interview.
const eligibility = "ms_80105_HeadOfFamilyEligible";
const dependents = "ms_80105_Dependents";
const dependentRule = "ms_head_of_family_dependent";
const rawStatus = graphlib.FilingStatus.head_of_household();
const rawMS = new graphlib.Runtime(graphs.get(2024), rawStatus);
assert.equal(rawMS.eval(eligibility), 1);
assert.throws(
  () => rawMS.checkInvariants([dependentRule]),
  (error) => error.code === "invariant_failed" && error.identifier === dependentRule &&
    error.details.left === 1 && error.details.right === 0,
);
rawMS.set(dependents, 1);
rawMS.checkInvariants([dependentRule]);
assert.throws(() => rawMS.set(dependents, -1), { code: "fact_value_domain" });
assert.throws(() => rawMS.set(dependents, Number.MAX_SAFE_INTEGER + 1), { code: "fact_value_domain" });
assert.throws(() => rawMS.set(dependents, false), { code: "fact_value_domain" });
assert.throws(() => rawMS.set("ms_80105_TaxpayerAGI", true), { code: "fact_value_domain" });
assert.equal(rawMS.eval(dependents), 1);
rawMS.set(dependents, 0);
rawMS.set(eligibility, 0);
rawMS.checkInvariants([dependentRule]);
rawMS.unset(eligibility);
rawMS.setFilingStatus(graphlib.FilingStatus.qualifying_widow());
assert.throws(() => rawMS.eval(eligibility), { code: "required_fact" });
rawMS.set(eligibility, 0);
rawMS.checkInvariants([dependentRule]);

const rawJoint = new graphlib.Runtime(graphs.get(2024), graphlib.FilingStatus.married_joint());
const spouseColumn = "ms_80105_L13B_spouse_ms_agi";
rawJoint.set("ms_80105_UsePreparedAGI", 1);
rawJoint.set("ms_80105_PreparedHouseholdAGI", 50000);
rawJoint.set("ms_80105_SpouseAGI", 20000);
assert.equal(rawJoint.eval(spouseColumn), 20000);
rawJoint.set("ms_80105_PreparedSpouseAGI", 0);
assert.equal(rawJoint.eval(spouseColumn), 0);
rawJoint.set("ms_80105_TaxpayerAGI", 0);
assert.equal(rawJoint.eval(spouseColumn), 20000);
rawJoint.unset("ms_80105_SpouseAGI");
assert.throws(() => rawJoint.eval(spouseColumn), { code: "required_fact" });

const legacyGraph = graphlib.Graph.fromJson(JSON.stringify({
  meta: { schema_version: 2 },
  nodes: { 0: { id: 0, name: "legacy", op: { type: "input" } } },
  inputs: [0],
  outputs: [0],
}));
const legacyRaw = new graphlib.Runtime(legacyGraph, rawStatus);
legacyRaw.set("legacy", true);
assert.equal(legacyRaw.eval("legacy"), 1);

const fixture = JSON.parse(graphs.get(2024).toJson());
const stubId = Object.keys(fixture.nodes).length + 1000;
fixture.nodes[stubId] = {
  id: stubId,
  name: "fixture_gap",
  op: { type: "unimplemented", bead: "toy", reason: "WASM contract fixture" },
};
const rule = fixture.invariants.find(({ id }) => id === "ms_head_of_family_dependent");
assert.ok(rule, "fixture invariant ms_head_of_family_dependent is missing");
const literal = rule.predicates[0].left;
assert.equal(literal.type, "integer");
literal.value = "9007199254740991";
const roundTrip = graphlib.Graph.fromJson(JSON.stringify(fixture));
const restored = JSON.parse(roundTrip.toJson()).invariants.find(({ id }) => id === rule.id);
assert.equal(restored.predicates[0].left.value, literal.value);
const rawFixture = new graphlib.Runtime(roundTrip, rawStatus);
assert.equal(rawFixture.eval("fixture_gap"), 0);
assert.throws(() => rawFixture.set("fixture_gap", 1), { code: "stub_write" });
literal.value = "9007199254740992";
assert.throws(() => graphlib.Graph.fromJson(JSON.stringify(fixture)), /canonical decimal/);

for (const testCase of contract.parity_cases) {
  const scenario = scenarioFromParityCase(contract, testCase);
  const validated = isValidatedJurisdiction(
    contract,
    testCase.jurisdiction,
    testCase.year,
  );
  const shareUrl = `#${serializeScenario(contract, scenario)}`;
  let computedScenario = scenario;
  if (validated) {
    computedScenario = parseScenario(contract, shareUrl);
    assert.deepEqual(
      computedScenario,
      scenario,
      `${testCase.id}: share URL changed the scenario`,
    );
  } else {
    assert.throws(
      () => parseScenario(contract, shareUrl),
      /not yet validated/,
      `${testCase.id}: a shared link to an unvalidated jurisdiction must be refused`,
    );
    assert.throws(
      () => calculateScenario(graphlib, graphs.get(testCase.year), contract, scenario),
      /not yet validated/,
      `${testCase.id}: the runtime must refuse an unvalidated jurisdiction`,
    );
  }
  const actual = calculateScenario(
    graphlib,
    graphs.get(testCase.year),
    contract,
    computedScenario,
    { allowUnvalidated: !validated },
  );

  for (const [name, expected] of Object.entries(testCase.expected)) {
    assert.ok(
      Math.abs(actual[name] - expected) <= 1e-6,
      `${testCase.id}/${name}: expected ${expected}, received ${actual[name]}`,
    );
  }
  if (testCase.expected_assumptions) {
    const reported = (actual.assumptions ?? []).map((note) => note.id);
    for (const id of testCase.expected_assumptions) {
      assert.ok(
        reported.includes(id),
        `${testCase.id}: expected the page to report ${id}, received ${reported.join(", ")}`,
      );
    }
  }
}

for (const testCase of contract.gradient_cases) {
  const scenario = scenarioFromParityCase(contract, testCase);
  const analysis = analyzeScenario(
    graphlib,
    graphs.get(testCase.year),
    contract,
    scenario,
    {
      allowUnvalidated: !isValidatedJurisdiction(
        contract,
        testCase.jurisdiction,
        testCase.year,
      ),
    },
  );
  const slopesWithheld =
    testCase.jurisdiction !== "US" && !contract.state_slopes.available;
  for (const [inputName, expectedParts] of Object.entries(testCase.expected)) {
    for (const [part, expected] of Object.entries(expectedParts)) {
      const actual = analysis.gradients[inputName][part];
      if (slopesWithheld && part !== "federal") {
        assert.equal(
          actual,
          null,
          `${testCase.id}/${inputName}/${part}: a state slope must be withheld`,
        );
        continue;
      }
      assert.ok(
        Math.abs(actual - expected) <= 1e-6,
        `${testCase.id}/${inputName}/${part}: expected ${expected}, received ${actual}`,
      );
    }
  }
}

const offered = Object.keys(contract.jurisdictions).filter((code) =>
  contract.supported_years.every((year) =>
    isValidatedJurisdiction(contract, code, year),
  ),
);
assert.deepEqual(
  new Set(offered),
  new Set(["US", "AZ", "CA", "IL", "IN", "MA", "ME", "MI", "MS", "NC", "NJ", "NY", "OH", "OR", "PA", "VA", "AK", "FL", "NV", "SD", "TN", "TX", "WA", "WY"]),
  "the calculator offers exactly the validated jurisdictions",
);

const illinois = {
  year: 2025,
  jurisdiction: "IL",
  filingStatus: "single",
  inputs: { ...scenarioFromParityCase(contract, contract.gradient_cases[0]).inputs },
};
illinois.inputs.w2_income = 85000;
const illinoisAnalysis = analyzeScenario(
  graphlib,
  graphs.get(2025),
  contract,
  illinois,
);
assert.ok(
  illinoisAnalysis.gradients.w2_income.federal > 0,
  "federal slopes stay available on a state return",
);
if (contract.state_slopes.available) {
  // Illinois 2025 flat rate on net income: 4.95% (IL Bulletin FY 2025-16),
  // through the whole-dollar rounding of every IL-1040 line.
  const { federal, state, total } = illinoisAnalysis.gradients.w2_income;
  assert.ok(
    Math.abs(state - 0.0495) <= 1e-12,
    `the IL state slope is the 4.95% flat rate, received ${state}`,
  );
  assert.ok(
    Math.abs(total - (federal + state)) <= 1e-12,
    "the total slope is the federal plus the state slope",
  );
} else {
  assert.equal(illinoisAnalysis.gradients.w2_income.state, null);
  assert.equal(illinoisAnalysis.gradients.w2_income.total, null);
  const illinoisAttempt = analyzeScenario(
    graphlib,
    graphs.get(2025),
    contract,
    illinois,
    { includeStateSlopes: true, allowUnvalidated: false },
  );
  assert.equal(
    illinoisAttempt.gradients.w2_income.state,
    null,
    "no caller option restores a withheld state slope",
  );
  assert.equal(illinoisAttempt.gradients.w2_income.total, null);
}
assert.ok(illinoisAnalysis.results.state_total_tax > 0);

// Mississippi, 2024 (2025 is in scope too since tenforty-s48h.77 closed).
const mississippi = { ...illinois, year: 2024, jurisdiction: "MS" };
assert.ok(
  calculateScenario(graphlib, graphs.get(2024), contract, mississippi)
    .state_total_tax > 0,
  "a Single MS return computes",
);
for (const filingStatus of [
  "married_joint",
  "qualifying_widow",
  "head_of_household",
]) {
  assert.throws(
    () =>
      calculateScenario(graphlib, graphs.get(2024), contract, {
        ...mississippi,
        filingStatus,
      }),
    (error) =>
      error instanceof BrowserContractError &&
      /calculator doesn't collect yet/.test(error.message) &&
      typeof error.detail === "string" &&
      error.detail.length > 0,
    `MS ${filingStatus} needs facts the browser cannot supply`,
  );
}
for (const [name, fact] of [
  ["schedule_1_income", "taxable_other_income"],
  ["itemized_deductions", "itemized_deductions"],
]) {
  assert.throws(
    () =>
      calculateScenario(graphlib, graphs.get(2024), contract, {
        ...mississippi,
        inputs: { ...mississippi.inputs, [name]: 1000 },
      }),
    new RegExp(`browser cannot supply state_facts\\.MS\\.${fact}`),
    `a nonzero ${name} needs a Mississippi fact the browser cannot supply, as Python requires it`,
  );
}

for (const year of [2024, 2025]) {
  for (const jurisdiction of ["NC", "MD", "ME"]) {
    const prepared = {
      year,
      jurisdiction,
      filingStatus: "single",
      inputs: { w2_income: 100_000, itemized_deductions: 1_000 },
    };
    const scope = { allowUnvalidated: jurisdiction === "MD" };
    if (jurisdiction === "MD") {
      assert.equal(isValidatedJurisdiction(contract, jurisdiction, year), false);
      assert.throws(
        () => calculateScenario(graphlib, graphs.get(year), contract, prepared),
        new RegExp(`not yet validated for MD ${year}.*tenforty-scvq`),
      );
    }
    const missing = new RegExp(`state_facts[.]${jurisdiction}[.]itemized_deductions`);
    assert.throws(
      () => calculateScenario(graphlib, graphs.get(year), contract, prepared, scope),
      missing,
    );
    const standard = {
      ...prepared,
      inputs: { ...prepared.inputs, standard_or_itemized: "Standard" },
    };
    const runStandard = () =>
      calculateScenario(graphlib, graphs.get(year), contract, standard, scope);
    if (jurisdiction === "NC") {
      assert.throws(runStandard, missing);
      assert.throws(
        () => calculateScenario(graphlib, graphs.get(year), contract, {
          ...prepared,
          filingStatus: "married_separate",
          inputs: { w2_income: 100_000 },
        }),
        // NC Married/Sep needs state_facts.NC.spouse_claims_itemized_deductions,
        // which the calculator does not collect (tenforty-nbkr).
        /doesn't collect yet/,
      );
    } else {
      assert.doesNotThrow(runStandard);
    }
  }
}

for (const value of ["true", 1, null]) {
  assert.throws(
    () =>
      new BrowserTaxRuntime(graphlib, graphs.get(2025), contract, {
        year: 2025,
        jurisdiction: "CA",
        filingStatus: "single",
        allowUnvalidated: value,
      }),
    /allowUnvalidated must be true or false/,
    `allowUnvalidated=${JSON.stringify(value)} must not acknowledge`,
  );
}

const ordinaryScenario = scenarioFromParityCase(
  contract,
  contract.gradient_cases.find(({ id }) => id === "ordinary-bracket"),
);
const ordinaryCurve = sweepScenario(
  graphlib,
  graphs.get(ordinaryScenario.year),
  contract,
  ordinaryScenario,
  "w2_income",
);
assert.equal(ordinaryCurve.length, 57);
assert.equal(ordinaryCurve[0].input, 0);
assert.equal(ordinaryCurve.at(-1).input, 200000);
assert.ok(
  ordinaryCurve.every(
    (point, index) => index === 0 || point.total >= ordinaryCurve[index - 1].total,
  ),
  "ordinary wage curve must remain monotone",
);

const staleContract = structuredClone(contract);
staleContract.inputs.w2_income.federal_nodes = ["us_1040_wages"];
assert.throws(
  () => validateBrowserContract(staleContract, graphs.get(2024), 2024),
  BrowserContractError,
);
assert.throws(
  () => validateBrowserContract(contract, graphs.get(2024), 2025),
  BrowserContractError,
);

// One runtime, two engines: values are exact, solves float. A solve must leave
// both at the same point, on success and on failure.
function toyGraph(op) {
  return graphlib.Graph.fromJson(
    JSON.stringify({
      meta: { schema_version: 2 },
      nodes: {
        0: { id: 0, name: "x", op: { type: "input" } },
        1: { id: 1, name: "y", op },
        2: { id: 2, op: { type: "literal", value: { n: "0", d: "1" } } },
      },
      inputs: [0],
      outputs: [1],
    }),
  );
}
{
  const identity = toyGraph({ type: "add", left: 0, right: 2 });
  const runtime = new graphlib.Runtime(identity, graphlib.FilingStatus.single());
  runtime.set("x", 1);
  assert.equal(runtime.solve("y", 2, "x", 1), 2);
  assert.equal(runtime.eval("y"), 2, "eval must read the solved input");
  runtime.set("x", 1);
  assert.throws(() => runtime.solve("y", -5, "x", 1));
  assert.equal(runtime.eval("y"), 1, "a failed solve must leave the input as set");
}
{
  const square = toyGraph({ type: "mul", left: 0, right: 0 });
  const runtime = new graphlib.Runtime(square, graphlib.FilingStatus.single());
  runtime.set("x", 1e308);
  let failure;
  try {
    runtime.eval("y");
  } catch (error) {
    failure = error;
  }
  assert.ok(failure, "an exact result with no float view must throw");
  assert.equal(failure.code, "float_overflow");
  assert.equal(failure.category, "domain");
  assert.equal(failure.stage, "output");
}

for (const year of [2024, 2025]) {
  for (const [jurisdiction, axis] of [
    ["CA", "schedule_1_income"],
    ["CA", "incentive_stock_option_gains"],
    ["OH", "rental_income"],
    ["NJ", "itemized_deductions"],
    ["VA", "itemized_deductions"],
  ]) {
    const household = {
      year, jurisdiction, filingStatus: "single",
      inputs: { w2_income: 60000, [axis]: 0 },
    };
    const analyze = (inputs) =>
      analyzeScenario(graphlib, graphs.get(year), contract, { ...household, inputs });
    const { gradients } = analyze(household.inputs);
    assert.ok(Number.isFinite(gradients[axis].federal));
    assert.equal(gradients[axis].state, null, jurisdiction + "/" + axis);
    assert.equal(gradients[axis].total, null);
    assert.throws(
      () => analyze({ ...household.inputs, [axis]: 0.01 }),
      /browser cannot supply/,
    );
    if (contract.state_slopes.available) {
      assert.ok(Number.isFinite(gradients.w2_income.total));
      if (jurisdiction === "VA") {
        const standard = analyze({ ...household.inputs, standard_or_itemized: "Standard" });
        assert.ok(Number.isFinite(standard.gradients[axis].total));
      }
    }
  }
}

console.log(
  `WASM browser contract passed: ${contract.parity_cases.length} value cases, ${contract.gradient_cases.length} gradient regions, ${contract.supported_years.length} tax years, and ${offered.length} of ${Object.keys(contract.jurisdictions).length} jurisdictions offered`,
);
