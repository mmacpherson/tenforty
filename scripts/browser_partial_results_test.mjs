// Browser-only compatibility witnesses; no WASM engine or generated graph required.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import vm from "node:vm";
import { BrowserContractError } from "../crates/tenforty-graph/demo/browser_contract.js";

const app = readFileSync(new URL("../crates/tenforty-graph/demo/app.js", import.meta.url), "utf8");
const boundary = readFileSync(new URL("../crates/tenforty-graph/demo/browser_contract.js", import.meta.url), "utf8");
const calculator = readFileSync(new URL("../crates/tenforty-graph/demo/calculator.js", import.meta.url), "utf8");
function source(file, name) {
  const start = file.indexOf(`function ${name}(`);
  assert.notEqual(start, -1, name);
  const prefix = file.slice(start - 6, start) === "async " ? "async " : "";
  return prefix + file.slice(start, file.indexOf("\n}\n", start) + 2);
}

// The boundary retains a typed error's original identity and all useful fields.
const boundaryContext = vm.createContext({ BrowserContractError });
vm.runInContext(source(boundary, "evaluateGradientVector"), boundaryContext);
for (const code of ["unresolved_side", "unresolved_limit", "resource_limit", "division_by_zero"]) {
  const cause = Object.assign(new Error(`failure ${code}`), { code, stage: "directional", node: 17, operand: 9 });
  boundaryContext.runtime = { gradientVector() { throw cause; } };
  assert.throws(
    () => vm.runInContext('evaluateGradientVector(runtime, ["out"], [["x"]], "test")', boundaryContext),
    (error) => error instanceof BrowserContractError && error.cause === cause && error.code === code && error.stage === "directional" && error.node === 17 && error.operand === 9,
  );
}

// Evaluation is mandatory; a failed optional vector is returned as an error
// alongside the already-computed current point, without an invented slope.
let pointFailure = null;
let gradientFailure = null;
const calculatorContext = vm.createContext({
  BrowserTaxRuntime: class {
    setInputs() {}
    evaluate() { if (pointFailure) throw pointFailure; return { total_tax: 123 }; }
    gradientVectors() { if (gradientFailure) throw gradientFailure; return { w2_income: { federal: 0.1, state: 0.05, total: 0.15 } }; }
  },
});
vm.runInContext(source(calculator, "analyzeScenario"), calculatorContext);
calculatorContext.scenario = { year: 2025, jurisdiction: "US", filingStatus: "single", inputs: {} };
for (const code of ["unresolved_side", "unresolved_limit", "resource_limit", "division_by_zero"]) {
  gradientFailure = Object.assign(new Error(code), { code });
  const result = vm.runInContext('analyzeScenario({}, {}, {}, scenario)', calculatorContext);
  assert.equal(result.results.total_tax, 123);
  assert.equal(result.gradients, null);
  assert.equal(result.gradientError, gradientFailure);
}
gradientFailure = null;
pointFailure = new Error("point failed");
assert.throws(() => vm.runInContext('analyzeScenario({}, {}, {}, scenario)', calculatorContext), /point failed/);

// Exercise actual calculate/renderAnalysis handlers with a small DOM. Each
// calculation must replace stale optional outputs, while point failures clear.
const elements = new Map();
function element(id) {
  if (!elements.has(id)) elements.set(id, { textContent: "old", hidden: false, attrs: {}, children: ["old"], classList: { add() {}, remove() {}, toggle() {} }, setAttribute(k, v) { this.attrs[k] = v; }, closest() { return this; }, replaceChildren(...nodes) { this.children = nodes; } });
  return elements.get(id);
}
let analysisMode = "good", gradientCode = "unresolved_side", jurisdiction = "US", curveFailure = null, graphPromise = null, renderedPoints = [];
const ctx = vm.createContext({
  contract: { state_slopes: { available: false, summary: "State slope withheld by scope." } },
  byId: element,
  setText: (id, value) => { element(id).textContent = String(value); },
  document: { querySelectorAll: () => [] },
  readScenario: () => ({ year: 2025, jurisdiction, inputs: { w2_income: 1 } }),
  updateUnsupportedInputs() {}, loadGraph: () => graphPromise ?? Promise.resolve({}),
  graphlib: {}, performance: { now: () => 0 }, updateAddressBar() {},
  analyzeScenario() {
    if (analysisMode === "point-error") throw new Error("point failed");
    if (analysisMode === "gradient-error") return { results: { total_tax: 123 }, gradients: null, gradientError: Object.assign(new Error("refused"), { code: gradientCode }) };
    return { results: { total_tax: analysisMode === "newer" ? 456 : 123 }, gradients: { w2_income: { federal: 0.1, state: 0.05, total: 0.15 } }, gradientError: null };
  },
  sweepScenario() { if (curveFailure) throw curveFailure; return [{ input: 0, total: 0 }, { input: 1, total: 1 }]; },
  renderResults(result) { renderedPoints.push(result.total_tax); element("total-tax").textContent = String(result.total_tax); },
  renderCurve() { element("tax-curve").hidden = false; element("tax-curve").textContent = "fresh curve"; },
  renderSensitivities() { element("sensitivity-list").replaceChildren("fresh sensitivity"); },
  selectedJurisdiction: () => ({ name: "Federal" }),
  SENSITIVITY_INPUTS: { w2_income: { action: "Earn $1 more", shortLabel: "Wages" } },
  formatCents: String, formatPercent: String,
});
const functions = ["clearResults", "showError", "renderAnalysis", "calculate"];
vm.runInContext('let scenario; let calculationSequence = 0; const selectedCurveInput = "w2_income";\n' + functions.map((name) => source(app, name)).join("\n") + '\nconst originalRenderAnalysis = renderAnalysis; renderAnalysis = (...args) => { globalThis.lastAnalysis = args[0]; return originalRenderAnalysis(...args); };', ctx);
await vm.runInContext("calculate()", ctx);
assert.equal(element("next-dollar-cents").textContent, "15.0");
analysisMode = "gradient-error";
await vm.runInContext("calculate()", ctx);
assert.equal(element("total-tax").textContent, "123");
assert.match(element("derivative-interpretation").textContent, /unavailable/i);
assert.equal(element("next-dollar-total").textContent, "—");
assert.equal(element("next-dollar-cents").textContent, "unavailable");
assert.deepEqual(element("sensitivity-list").children, []);
for (const [code, explanation] of [["unresolved_limit", /unavailable/i], ["resource_limit", /limit/i], ["division_by_zero", /undefined/i]]) {
  gradientCode = code;
  await vm.runInContext("calculate()", ctx);
  assert.equal(element("total-tax").textContent, "123");
  assert.match(element("derivative-interpretation").textContent, explanation);
  assert.equal(element("next-dollar-total").textContent, "—");
}
jurisdiction = "CA";
gradientCode = "unresolved_side";
await vm.runInContext("calculate()", ctx);
assert.match(element("derivative-interpretation").textContent, /unavailable/i);
assert.match(element("derivative-interpretation").textContent, /withheld by scope/i);
ctx.contract.state_slopes.available = true;
vm.runInContext('renderAnalysis({ gradients: { w2_income: { federal: 0.1, state: null, total: null } } }, null, "w2_income")', ctx);
assert.match(element("derivative-interpretation").textContent, /requires state information/);
assert.equal(element("next-dollar-federal").textContent, "0.1");
assert.equal(element("next-dollar-state").textContent, "withheld");
assert.equal(element("next-dollar-total").textContent, "—");
ctx.contract.state_slopes.available = false;
jurisdiction = "US";
analysisMode = "good";
curveFailure = new Error("curve failed");
await vm.runInContext("calculate()", ctx);
assert.equal(element("total-tax").textContent, "123");
assert.equal(element("next-dollar-cents").textContent, "15.0");
assert.equal(element("tax-curve").attrs.visibility, "hidden");
assert.match(element("curve-summary").textContent, /unavailable/i);
assert.equal(element("curve-error").hidden, false);
assert.match(element("curve-error").textContent, /unavailable/i);
for (const [code, explanation] of [["resource_limit", /limit/i], ["division_by_zero", /undefined/i], ["unresolved_side", /side/i], ["unresolved_limit", /limit/i]]) {
  const original = Object.assign(new Error(code), { code, stage: "directional", node: 17, operand: 9 });
  curveFailure = original;
  await vm.runInContext("calculate()", ctx);
  assert.equal(element("total-tax").textContent, "123");
  assert.equal(element("next-dollar-cents").textContent, "15.0");
  assert.match(element("curve-error").textContent, explanation);
  assert.equal(ctx.lastAnalysis.curveError, original);
  assert.equal(ctx.lastAnalysis.curveError.node, 17);
}
curveFailure = null;
analysisMode = "point-error";
await vm.runInContext("calculate()", ctx);
assert.equal(element("total-tax").textContent, "—");
assert.equal(element("analysis-lab").hidden, true);
// A delayed old graph load cannot publish after the newest calculation.
let release;
graphPromise = new Promise((resolve) => { release = resolve; });
analysisMode = "good";
const old = vm.runInContext("calculate()", ctx);
graphPromise = null;
analysisMode = "newer";
await vm.runInContext("calculate()", ctx);
release({});
await old;
assert.equal(element("total-tax").textContent, "456");
assert.equal(renderedPoints.at(-1), 456);

// A state's reported assumptions render beside its figures, one item each,
// tagged with the Python assumption id; none hides the block.
const noteElements = new Map();
const noteContext = vm.createContext({
  byId: (id) => {
    if (!noteElements.has(id)) noteElements.set(id, { hidden: true, textContent: "", children: ["stale"], replaceChildren(...nodes) { this.children = nodes; } });
    return noteElements.get(id);
  },
  setText: (id, value) => { noteContext.byId(id).textContent = String(value); },
  document: { createElement: () => ({ attrs: {}, setAttribute(k, v) { this.attrs[k] = v; } }) },
});
vm.runInContext(source(app, "renderAssumptions"), noteContext);
noteContext.notes = [{ id: "nj.nj_1040.line_29.retirement_facts_assumed", text: "taken as under 62" }];
vm.runInContext('renderAssumptions(notes, { name: "New Jersey" })', noteContext);
assert.equal(noteContext.byId("state-notes").hidden, false);
assert.equal(noteContext.byId("state-notes-label").textContent, "New Jersey assumptions");
assert.equal(noteContext.byId("state-notes-list").children.length, 1);
assert.equal(noteContext.byId("state-notes-list").children[0].textContent, "taken as under 62");
assert.equal(noteContext.byId("state-notes-list").children[0].attrs["data-assumption"], "nj.nj_1040.line_29.retirement_facts_assumed");
vm.runInContext('renderAssumptions([], { name: "New Jersey" })', noteContext);
assert.equal(noteContext.byId("state-notes").hidden, true);
assert.deepEqual(noteContext.byId("state-notes-list").children, []);
console.log("Browser partial-result compatibility passed.");
