// Function-level DOM stubs: exercise the shipped handlers, not a browser engine.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import vm from "node:vm";
import { BrowserTaxRuntime } from "../crates/tenforty-graph/demo/browser_contract.js";

const source = readFileSync(
  new URL("../crates/tenforty-graph/demo/app.js", import.meta.url),
  "utf8",
);
function functionSource(name) {
  const start = source.indexOf(`function ${name}(`);
  assert.notEqual(start, -1);
  const prefix = source.slice(start - 6, start) === "async " ? "async " : "";
  return prefix + source.slice(start, source.indexOf("\n}\n", start) + 2);
}
const elements = new Map();
function element(id) {
  if (!elements.has(id)) {
    elements.set(id, {
      textContent: "previous result",
      hidden: false,
      value: "",
      valueAsNumber: NaN,
      validity: { badInput: false },
      classList: { add() {}, remove() {}, toggle() {} },
      setAttribute() {},
      closest() { return this; },
      replaceChildren(...children) { this.children = children; },
    });
  }
  return elements.get(id);
}
let evaluations = 0;
let addressUpdates = 0;
const context = vm.createContext({
  contract: { inputs: { w2_income: { type: "money", label: "Wages" } } },
  BrowserContractError: Error,
  byId: element,
  setText: (id, value) => { element(id).textContent = value; },
  document: { querySelectorAll: () => [] },
  updateUnsupportedInputs() {},
  loadGraph: async () => ({}),
  graphlib: {},
  performance: { now: () => 0 },
  analyzeScenario() {
    evaluations++;
    return { results: {}, gradients: { w2_income: { federal: 0.1, state: 0.05, total: 0.15 } } };
  },
  sweepScenario: () => [],
  SENSITIVITY_INPUTS: { w2_income: { action: "Earn $1 more" } },
  selectedJurisdiction: () => ({ name: "Federal" }),
  formatCents: String,
  formatPercent: String,
  renderCurve() { element("tax-curve").textContent = "fresh curve"; },
  renderSensitivities() { element("sensitivity-list").textContent = "fresh sensitivities"; },
  renderResults() {},
  updateAddressBar() { addressUpdates++; },
});
vm.runInContext(
  'let scenario; let calculationSequence = 0; const selectedCurveInput = "w2_income";\n' +
    ["readScenario", "clearResults", "showError", "renderAnalysis", "calculate"].map(functionSource).join("\n"),
  context,
);
element("tax-year").value = "2025";
element("jurisdiction").value = "US";
element("filing-status").value = "single";
const wage = element("input-w2_income");
assert.equal(vm.runInContext("readScenario()", context).inputs.w2_income, 0);
wage.validity.badInput = true; // Native number inputs can be empty while invalid.
assert.throws(() => vm.runInContext("readScenario()", context), /Wages.*finite/);
await vm.runInContext("calculate()", context);
assert.equal(evaluations, 0);
assert.equal(addressUpdates, 0);
assert.equal(element("total-tax").textContent, "—");
assert.equal(element("error-banner").hidden, false);
wage.validity.badInput = false;
wage.value = "1e999";
wage.valueAsNumber = Infinity;
assert.throws(() => vm.runInContext("readScenario()", context), /Wages.*finite/);
wage.value = "1234.56";
wage.valueAsNumber = 1234.56;
assert.equal(vm.runInContext("readScenario()", context).inputs.w2_income, 1234.56);
await vm.runInContext("calculate()", context);
assert.equal(evaluations, 1);
assert.equal(addressUpdates, 1);
assert.equal(element("analysis-lab").hidden, false);
assert.equal(element("tax-curve").textContent, "fresh curve");
assert.equal(element("sensitivity-list").textContent, "fresh sensitivities");
wage.validity.badInput = true;
await vm.runInContext("calculate()", context);
assert.equal(element("analysis-lab").hidden, true);
assert.equal(element("next-dollar-total").textContent, "—");
assert.equal(addressUpdates, 1);
wage.validity.badInput = false;
await vm.runInContext("calculate()", context);
assert.equal(element("analysis-lab").hidden, false);
assert.equal(element("next-dollar-cents").textContent, "15.0");
assert.equal(addressUpdates, 2);
console.log("Browser UI handler regressions passed (DOM stubs).");

// Share links and the jurisdiction menu agree (tenforty-s48h.77). The menu
// offers a state only when every supported year is validated; a link naming a
// state validated for its own year but not offered (MS 2024 while MS 2025 was
// out of scope) used to render a select with no matching option and then
// calculate an empty jurisdiction. The calculator boundary now refuses it with
// a notice. No real state is half-validated today, so the refusal runs against
// a stand-in contract where Mississippi is validated for 2024 only; the menu
// and link agreement runs against both the real contract and the stand-in.
{
  const calculator = await import("../crates/tenforty-graph/demo/calculator.js");
  const browserContract = await import(
    "../crates/tenforty-graph/demo/browser_contract.js"
  );
  const realContract = JSON.parse(
    readFileSync(
      new URL("../crates/tenforty-graph/demo/browser_contract.json", import.meta.url),
      "utf8",
    ),
  );
  const halfValidated = structuredClone(realContract);
  halfValidated.jurisdictions.MS.validated = { 2024: true, 2025: false };
  halfValidated.jurisdictions.MS.exclusion_reasons = {
    2024: [],
    2025: ["stand-in"],
  };
  assert.match(
    functionSource("populateInterface"),
    /isOfferedJurisdiction\(contract, code\)/,
    "the menu uses the same offered-jurisdiction rule as the link boundary",
  );
  const linkHarness = (contract) => {
    const elements = new Map();
    const element = (id) => {
      if (!elements.has(id)) elements.set(id, { textContent: "", hidden: true });
      return elements.get(id);
    };
    const context = vm.createContext({
      contract,
      byId: element,
      parseScenario: calculator.parseScenario,
      isOfferedJurisdiction: calculator.isOfferedJurisdiction,
      offeredJurisdictions: calculator.offeredJurisdictions,
      isValidatedJurisdiction: browserContract.isValidatedJurisdiction,
      UnvalidatedJurisdictionError: browserContract.UnvalidatedJurisdictionError,
    });
    vm.runInContext(
      [
        "parseCalculatorLink",
        "coverageSentence",
        "validatedYearsSentence",
        "showShareLinkNotice",
      ]
        .map(functionSource)
        .join("\n"),
      context,
    );
    return { context, element };
  };
  for (const contract of [realContract, halfValidated]) {
    const { context } = linkHarness(contract);
    const offered = new Set(calculator.offeredJurisdictions(contract));
    for (const code of Object.keys(contract.jurisdictions)) {
      for (const year of contract.supported_years) {
        const link = `?year=${year}&jurisdiction=${code}&filing_status=single`;
        let parsed = null;
        try {
          parsed = vm.runInContext(`parseCalculatorLink(${JSON.stringify(link)})`, context);
        } catch (error) {
          assert.ok(
            error instanceof browserContract.UnvalidatedJurisdictionError,
            `${code} ${year}: ${error}`,
          );
          assert.ok(!offered.has(code), `${code} is offered but its ${year} link failed`);
          continue;
        }
        assert.ok(offered.has(parsed.jurisdiction), `${code} ${year} has no menu option`);
      }
    }
  }
  assert.ok(!calculator.isOfferedJurisdiction(halfValidated, "MS"));
  assert.ok(browserContract.isValidatedJurisdiction(halfValidated, "MS", 2024));
  {
    const { context: linkContext, element: linkElement } = linkHarness(halfValidated);
    let refusal = null;
    try {
      vm.runInContext(
        'parseCalculatorLink("?year=2024&jurisdiction=MS&filing_status=single")',
        linkContext,
      );
    } catch (error) {
      refusal = error;
    }
    assert.ok(refusal instanceof browserContract.UnvalidatedJurisdictionError);
    linkContext.shareError = refusal;
    vm.runInContext("showShareLinkNotice(shareError)", linkContext);
    const notice = linkElement("notice-message").textContent;
    assert.equal(linkElement("notice-banner").hidden, false);
    assert.match(linkElement("notice-title").textContent, /Mississippi/);
    assert.match(notice, /validated for Mississippi only in 2024/);
    assert.doesNotMatch(
      notice.split("The tax model")[0],
      /Mississippi/,
      "the coverage sentence does not list Mississippi",
    );
  }
  console.log("Share links match the jurisdiction menu.");
}

// Keep the partial-result contract in the existing browser UI/CI invocation.
await import("./browser_partial_results_test.mjs");

// Exercise the shipped browser assumption and its rendering using the generated contract.
const browserContract = JSON.parse(readFileSync(
  new URL("../crates/tenforty-graph/demo/browser_contract.json", import.meta.url), "utf8",
));
context.document.createElement = () => ({
  textContent: "",
  setAttribute(name, value) { this[name] = value; },
});
vm.runInContext(functionSource("renderAssumptions"), context);
for (const year of ["2024", "2025"]) {
  for (const [state, gain] of [["WA", 1_500_000], ["WA", 1], ["WA", 0], ["WA", -1], ["FL", 1_500_000]]) {
    const jurisdictionSpec = browserContract.jurisdictions[state];
    const runtime = Object.assign(Object.create(BrowserTaxRuntime.prototype), {
      contract: browserContract,
      yearKey: year,
      jurisdiction: state,
      jurisdictionSpec,
      filingStatus: "single",
      runtime: {
        set() {},
        eval() { return 0; },
        evalDerived() { return []; },
      },
    });
    runtime.setInputs({ w2_income: 60_000, long_term_capital_gains: gain });
    const result = runtime.evaluate();
    assert.equal(result.state_total_tax, 0);
    context.notes = result.assumptions;
    context.jurisdictionSpec = jurisdictionSpec;
    vm.runInContext("renderAssumptions(notes, jurisdictionSpec)", context);
    const shouldDiscloseWa = state === "WA" && gain > 0;
    assert.equal(element("state-notes").hidden, false);
    const notices = element("state-notes-list").children;
    const byIdMap = new Map(notices.map((n) => [n["data-assumption"], n]));
    assert.equal(
      byIdMap.has("federal.form_8959.line_1.w2_box_1_used_as_box_5"),
      true,
    );
    assert.match(
      byIdMap.get("federal.form_8959.line_1.w2_box_1_used_as_box_5").textContent,
      /W-2 box 5 equals box 1/,
    );
    if (shouldDiscloseWa) {
      assert.equal(notices.length, 2);
      assert.equal(
        byIdMap.has("wa.capital_gains_excise_tax_not_included"),
        true,
      );
      assert.match(
        byIdMap.get("wa.capital_gains_excise_tax_not_included").textContent,
        /separate excise tax/,
      );
    } else {
      assert.equal(notices.length, 1);
      assert.equal(
        byIdMap.has("wa.capital_gains_excise_tax_not_included"),
        false,
      );
    }
  }
}

// Exercise the Form 8959 W-2 box 5 assumption on federal-only ("US") returns:
// present for any positive wages, absent when w2_income is 0.
for (const year of ["2024", "2025"]) {
  const usSpec = browserContract.jurisdictions.US;
  for (const [wages, shouldDisclose] of [[0, false], [1, true], [199_000, true]]) {
    const runtime = Object.assign(Object.create(BrowserTaxRuntime.prototype), {
      contract: browserContract,
      yearKey: year,
      jurisdiction: "US",
      jurisdictionSpec: usSpec,
      filingStatus: "single",
      runtime: {
        set() {},
        eval() { return 0; },
        evalDerived() { return []; },
      },
    });
    runtime.setInputs({ w2_income: wages, taxable_interest: 1_000 });
    const result = runtime.evaluate();
    context.notes = result.assumptions;
    context.jurisdictionSpec = usSpec;
    vm.runInContext("renderAssumptions(notes, jurisdictionSpec)", context);
    assert.equal(element("state-notes").hidden, !shouldDisclose);
    assert.equal(element("state-notes-label").textContent, "Federal assumptions");
    const notices = element("state-notes-list").children;
    if (shouldDisclose) {
      assert.equal(notices.length, 1);
      assert.equal(
        notices[0]["data-assumption"],
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
      );
      assert.match(notices[0].textContent, /Form 8959/);
    } else {
      assert.equal(notices.length, 0);
    }
  }
}

// Opening an old share link must never put the return in an HTTP query.
const guideScript = readFileSync(
  new URL("../crates/tenforty-graph/demo/guide.js", import.meta.url),
  "utf8",
);
for (const [hash, search, expected] of [
  ["", "", null],
  ["#guide", "", null],
  ["#terminal", "", null],
  ["#browser", "", null],
  ["#compare", "", null],
  ["#privacy", "", null],
  ["", "?utm_source=demo", null],
  ["#calculator", "", "calculator.html"],
  ["#year=2025&jurisdiction=CA&w2_income=50000", "", "calculator.html#year=2025&jurisdiction=CA&w2_income=50000"],
  ["", "?year=2024&w2_income=50000", "calculator.html#year=2024&w2_income=50000"],
]) {
  let target = null;
  vm.runInNewContext(guideScript, {
    URLSearchParams,
    location: { hash, search, replace(url) { target = url; } },
    window: { addEventListener() {} },
    document: { getElementById() {}, querySelectorAll() { return []; } },
  });
  assert.equal(target, expected);
}
