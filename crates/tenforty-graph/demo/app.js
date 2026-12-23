import init, * as graphlib from "./pkg/graphlib.js";
import {
  BrowserContractError,
  UnvalidatedJurisdictionError,
  isValidatedJurisdiction,
  loadBrowserContract,
  loadVerifiedGraph,
} from "./browser_contract.js";
import {
  CURVE_INPUTS,
  INPUT_GROUPS,
  SENSITIVITY_INPUTS,
  analyzeScenario,
  createDefaultScenario,
  isOfferedJurisdiction,
  offeredJurisdictions,
  parseScenario,
  serializeScenario,
  sweepScenario,
} from "./calculator.js";

const CURRENCY_FORMATTER = new Intl.NumberFormat("en-US", {
  style: "currency",
  currency: "USD",
  maximumFractionDigits: 0,
});

let contract;
let scenario;
let calculationSequence = 0;
let toastTimer;
let selectedCurveInput = "w2_income";
const graphCache = new Map();
const CHOICE_LABELS = {
  Auto: "Automatic (larger)",
  Standard: "Standard deduction",
  Itemized: "Itemized deductions",
};

function byId(id) {
  return document.getElementById(id);
}

function formatCurrency(value) {
  return CURRENCY_FORMATTER.format(Math.abs(value) < 0.005 ? 0 : value);
}

function formatPercent(value) {
  return `${value.toFixed(1)}%`;
}

function formatCents(value) {
  const cents = value * 100;
  const sign = cents < -0.0005 ? "−" : "";
  return `${sign}${Math.abs(cents).toFixed(1)}¢`;
}

function formatAxisCurrency(value) {
  if (Math.abs(value) >= 1000) {
    const thousands = value / 1000;
    return `$${thousands >= 100 ? thousands.toFixed(0) : thousands.toFixed(1)}k`;
  }
  return `$${Math.round(value)}`;
}

function createTextElement(tagName, className, text) {
  const element = document.createElement(tagName);
  element.className = className;
  element.textContent = text;
  return element;
}

function createMoneyField(name, specification) {
  const field = document.createElement("div");
  field.className = "input-field money-field";
  field.dataset.inputField = name;

  const inputId = `input-${name}`;
  const descriptionId = `${inputId}-description`;
  const label = createTextElement("label", "", specification.label);
  label.htmlFor = inputId;

  const wrapper = document.createElement("div");
  wrapper.className = "money-input-wrap";
  wrapper.appendChild(createTextElement("span", "money-prefix", "$"));

  const input = document.createElement("input");
  input.type = "number";
  input.id = inputId;
  input.name = name;
  input.dataset.browserInput = name;
  input.step = "100";
  input.inputMode = "decimal";
  input.setAttribute("aria-describedby", descriptionId);
  if (!specification.allows_negative) input.min = "0";
  wrapper.appendChild(input);

  const description = createTextElement(
    "p",
    "field-description",
    specification.description,
  );
  description.id = descriptionId;

  field.append(label, wrapper, description);
  return field;
}

function createChoiceField(name, specification) {
  const field = document.createElement("div");
  field.className = "input-field choice-field";
  field.dataset.inputField = name;

  const inputId = `input-${name}`;
  const descriptionId = `${inputId}-description`;
  const label = createTextElement("label", "", specification.label);
  label.htmlFor = inputId;

  const select = document.createElement("select");
  select.id = inputId;
  select.name = name;
  select.dataset.browserInput = name;
  select.setAttribute("aria-describedby", descriptionId);
  for (const choice of specification.choices) {
    const option = document.createElement("option");
    option.value = choice;
    option.textContent = CHOICE_LABELS[choice] ?? choice;
    select.appendChild(option);
  }

  const description = createTextElement(
    "p",
    "field-description",
    specification.description,
  );
  description.id = descriptionId;

  field.append(label, select, description);
  return field;
}

function createBooleanField(name, specification) {
  const field = document.createElement("div");
  field.className = "input-field boolean-field";
  field.dataset.inputField = name;

  const inputId = `input-${name}`;
  const descriptionId = `${inputId}-description`;
  const copy = document.createElement("div");
  const label = createTextElement("label", "", specification.label);
  label.htmlFor = inputId;
  const description = createTextElement(
    "p",
    "field-description",
    specification.description,
  );
  description.id = descriptionId;
  copy.append(label, description);

  const switchLabel = document.createElement("label");
  switchLabel.className = "switch";
  switchLabel.setAttribute("aria-label", specification.label);
  const input = document.createElement("input");
  input.type = "checkbox";
  input.id = inputId;
  input.name = name;
  input.dataset.browserInput = name;
  input.setAttribute("aria-describedby", descriptionId);
  const track = document.createElement("span");
  track.className = "switch-track";
  switchLabel.append(input, track);

  field.append(copy, switchLabel);
  return field;
}

function createInputField(name) {
  const specification = contract.inputs[name];
  if (specification.type === "boolean") {
    return createBooleanField(name, specification);
  }
  if (specification.type === "choice") {
    return createChoiceField(name, specification);
  }
  return createMoneyField(name, specification);
}

function populateInterface() {
  const calculatorForm = byId("calculator-form");
  calculatorForm.insertBefore(
    byId("analysis-lab"),
    calculatorForm.querySelector(".results-column"),
  );

  const yearSelect = byId("tax-year");
  for (const year of [...contract.supported_years].reverse()) {
    const option = document.createElement("option");
    option.value = String(year);
    option.textContent = String(year);
    yearSelect.appendChild(option);
  }

  const filingStatusSelect = byId("filing-status");
  for (const [value, label] of Object.entries(contract.filing_statuses)) {
    const option = document.createElement("option");
    option.value = value;
    option.textContent = label;
    filingStatusSelect.appendChild(option);
  }

  const jurisdictionSelect = byId("jurisdiction");
  const jurisdictions = Object.entries(contract.jurisdictions)
    .filter(([code]) => isOfferedJurisdiction(contract, code))
    .sort(([leftCode, left], [rightCode, right]) => {
      if (leftCode === "US") return -1;
      if (rightCode === "US") return 1;
      return left.name.localeCompare(right.name);
    });
  for (const [code, specification] of jurisdictions) {
    const option = document.createElement("option");
    option.value = code;
    option.textContent = specification.name;
    jurisdictionSelect.appendChild(option);
  }

  for (const [containerId, inputNames] of Object.entries(INPUT_GROUPS)) {
    const container = byId(containerId);
    for (const name of inputNames)
      container.appendChild(createInputField(name));
  }

  const curveInput = byId("curve-input");
  for (const name of CURVE_INPUTS) {
    const option = document.createElement("option");
    option.value = name;
    option.textContent = SENSITIVITY_INPUTS[name].shortLabel;
    curveInput.appendChild(option);
  }
  curveInput.value = selectedCurveInput;

  const limitations = byId("limitations-list");
  for (const limitation of contract.limitations) {
    limitations.appendChild(createTextElement("p", "", limitation.summary));
  }
}

function svgElement(name, attributes = {}) {
  const element = document.createElementNS("http://www.w3.org/2000/svg", name);
  for (const [attribute, value] of Object.entries(attributes)) {
    element.setAttribute(attribute, String(value));
  }
  return element;
}

function curvePath(points, valueName, xScale, yScale) {
  return points
    .map(
      (point, index) =>
        `${index === 0 ? "M" : "L"}${xScale(point.input).toFixed(2)},${yScale(point[valueName]).toFixed(2)}`,
    )
    .join(" ");
}

function renderCurve(
  points,
  results,
  gradient,
  inputName,
  gradientError = null,
) {
  const width = 680;
  const height = 320;
  const margin = { top: 22, right: 18, bottom: 40, left: 58 };
  const innerWidth = width - margin.left - margin.right;
  const innerHeight = height - margin.top - margin.bottom;
  const minimumInput = points[0].input;
  const maximumInput = points.at(-1).input;
  const maximumTax = Math.max(
    1,
    ...points.flatMap((point) => [point.total, point.federal, point.state]),
  );
  const paddedMaximumTax = maximumTax * 1.08;
  const xScale = (value) =>
    margin.left +
    ((value - minimumInput) / (maximumInput - minimumInput)) * innerWidth;
  const yScale = (value) =>
    margin.top + innerHeight - (value / paddedMaximumTax) * innerHeight;

  byId("curve-total").setAttribute(
    "d",
    curvePath(points, "total", xScale, yScale),
  );
  byId("curve-federal").setAttribute(
    "d",
    curvePath(points, "federal", xScale, yScale),
  );
  byId("curve-state").setAttribute(
    "d",
    curvePath(points, "state", xScale, yScale),
  );

  const grid = byId("curve-grid");
  const labels = byId("curve-labels");
  grid.replaceChildren();
  labels.replaceChildren();
  for (let index = 0; index <= 4; index += 1) {
    const taxValue = (paddedMaximumTax * index) / 4;
    const y = yScale(taxValue);
    grid.appendChild(
      svgElement("line", {
        x1: margin.left,
        x2: width - margin.right,
        y1: y,
        y2: y,
      }),
    );
    const label = svgElement("text", {
      x: margin.left - 9,
      y: y + 4,
      "text-anchor": "end",
    });
    label.textContent = formatAxisCurrency(taxValue);
    labels.appendChild(label);
  }
  for (let index = 0; index <= 4; index += 1) {
    const inputValue =
      minimumInput + ((maximumInput - minimumInput) * index) / 4;
    const label = svgElement("text", {
      x: xScale(inputValue),
      y: height - 12,
      "text-anchor": index === 0 ? "start" : index === 4 ? "end" : "middle",
    });
    label.textContent = formatAxisCurrency(inputValue);
    labels.appendChild(label);
  }

  const currentInput = scenario.inputs[inputName];
  const currentTax = results.total_tax;
  const currentX = xScale(currentInput);
  const currentY = yScale(currentTax);
  const currentPoint = byId("curve-current");
  currentPoint.setAttribute("cx", currentX);
  currentPoint.setAttribute("cy", currentY);
  const guide = byId("curve-guide");
  guide.setAttribute("x1", currentX);
  guide.setAttribute("x2", currentX);
  guide.setAttribute("y1", currentY);
  guide.setAttribute("y2", margin.top + innerHeight);

  const tangentRadius = (maximumInput - minimumInput) * 0.075;
  const tangentStart = Math.max(minimumInput, currentInput - tangentRadius);
  const tangentEnd = Math.min(maximumInput, currentInput + tangentRadius);
  const tangent = byId("curve-tangent");
  tangent.setAttribute(
    "visibility",
    gradient.total === null ? "hidden" : "visible",
  );
  if (gradient.total === null) {
    const shortLabel = SENSITIVITY_INPUTS[inputName].shortLabel.toLowerCase();
    setText("curve-title", `as ${shortLabel} changes`);
    setText(
      "curve-summary",
      `Modeled total tax as ${shortLabel} ranges from ${formatCurrency(minimumInput)} to ${formatCurrency(maximumInput)}. This return is at ${formatCurrency(currentInput)} with ${formatCurrency(currentTax)} of modeled total tax. ${gradientError ? "The slope is unavailable for this return." : contract.state_slopes.summary}`,
    );
    return;
  }
  tangent.setAttribute("x1", xScale(tangentStart));
  tangent.setAttribute("x2", xScale(tangentEnd));
  tangent.setAttribute(
    "y1",
    yScale(currentTax + gradient.total * (tangentStart - currentInput)),
  );
  tangent.setAttribute(
    "y2",
    yScale(currentTax + gradient.total * (tangentEnd - currentInput)),
  );

  const shortLabel = SENSITIVITY_INPUTS[inputName].shortLabel.toLowerCase();
  setText("curve-title", `as ${shortLabel} changes`);
  setText(
    "curve-summary",
    `Modeled total tax as ${shortLabel} ranges from ${formatCurrency(minimumInput)} to ${formatCurrency(maximumInput)}. This return is at ${formatCurrency(currentInput)} with ${formatCurrency(currentTax)} of modeled total tax and a local slope of ${formatCents(gradient.total)} per dollar.`,
  );
}

function sensitivityNames(gradients) {
  const jurisdiction = selectedJurisdiction();
  const year = String(scenario.year);
  const required = jurisdiction.required_facts?.[year] ?? [];
  const unsupported = new Set([
    ...jurisdiction.unsupported_inputs[year],
    ...required.flatMap((requirement) => requirement.inputs),
  ]);
  const active = Object.keys(gradients).filter(
    (name) =>
      SENSITIVITY_INPUTS[name] &&
      !unsupported.has(name) &&
      Math.abs(scenario.inputs[name]) >= 0.005,
  );
  const staples = [
    "w2_income",
    "taxable_interest",
    "long_term_capital_gains",
    "qualified_dividends",
    "ordinary_dividends",
    "itemized_deductions",
    "incentive_stock_option_gains",
  ];
  return [...new Set([...active, ...staples])]
    .filter(
      (name) =>
        gradients[name] &&
        !unsupported.has(name) &&
        (name !== "qualified_dividends" ||
          scenario.inputs.ordinary_dividends >
            scenario.inputs.qualified_dividends),
    )
    .slice(0, 6);
}

function renderSensitivities(gradients) {
  const list = byId("sensitivity-list");
  list.replaceChildren();
  for (const name of sensitivityNames(gradients)) {
    const metadata = SENSITIVITY_INPUTS[name];
    const element = document.createElement(
      metadata.curveMaximum ? "button" : "div",
    );
    element.className = "sensitivity-item";
    const withheld = gradients[name].total === null;
    const shown = withheld ? gradients[name].federal : gradients[name].total;
    if (metadata.curveMaximum) {
      element.type = "button";
      element.dataset.curveInput = name;
      element.setAttribute(
        "aria-label",
        `Plot ${metadata.shortLabel}: ${formatCents(shown)} of ${withheld ? "federal " : ""}tax per dollar`,
      );
    }
    element.append(
      createTextElement("span", "sensitivity-action", metadata.action),
      createTextElement(
        "strong",
        shown < 0 ? "negative" : "",
        formatCents(shown),
      ),
      createTextElement(
        "small",
        "",
        withheld
          ? "federal only · state slope withheld"
          : `${formatCents(gradients[name].federal)} federal · ${formatCents(gradients[name].state)} state`,
      ),
    );
    list.appendChild(element);
  }
}

function renderAnalysis(analysis, curvePoints, inputName) {
  const metadata = SENSITIVITY_INPUTS[inputName];
  const unavailable = analysis.gradientError != null;
  const gradient = unavailable
    ? { federal: null, state: null, total: null }
    : analysis.gradients[inputName];
  const jurisdiction = selectedJurisdiction();
  const withheld = gradient.total === null;
  setText("analysis-action", metadata.action);
  setText(
    "next-dollar-cents",
    unavailable
      ? "unavailable"
      : withheld
        ? "withheld"
        : (gradient.total * 100).toFixed(1),
  );
  byId("next-dollar-cents").classList.toggle("is-withheld", withheld);
  byId("next-dollar-unit").hidden = withheld;
  setText(
    "next-dollar-federal",
    unavailable ? "—" : formatCents(gradient.federal),
  );
  setText(
    "next-dollar-state-label",
    scenario.jurisdiction === "US" ? "No state selected" : jurisdiction.name,
  );
  setText(
    "next-dollar-state",
    unavailable ? "—" : withheld ? "withheld" : formatCents(gradient.state),
  );
  setText(
    "next-dollar-total",
    withheld ? "—" : formatPercent(gradient.total * 100),
  );
  const slopeMessage = unavailable
    ? analysis.gradientError.code === "resource_limit"
      ? "Slope unavailable: the calculation limit was reached."
      : analysis.gradientError.code === "division_by_zero"
        ? "Slope unavailable: the calculation is undefined on the selected side."
        : analysis.gradientError.code === "unresolved_side"
          ? "Slope unavailable: the selected side could not be determined."
          : analysis.gradientError.code === "unresolved_limit"
            ? "Slope unavailable: the right-hand limit could not be determined."
            : "Slope unavailable for this return."
    : withheld
      ? contract.state_slopes.available
        ? "Only the federal rate is available. Increasing this amount requires state information the calculator cannot collect."
        : contract.state_slopes.summary
      : metadata.reclassification
        ? "This reclassifies an existing ordinary-dividend dollar; it is not the cost of earning another dollar."
        : "This is the composed right-hand effect at the current return—not your effective rate.";
  const scopeWithheld =
    scenario.jurisdiction !== "US" && !contract.state_slopes.available;
  setText(
    "derivative-interpretation",
    unavailable && scopeWithheld
      ? `${slopeMessage} ${contract.state_slopes.summary}`
      : slopeMessage,
  );
  if (curvePoints === null) {
    byId("tax-curve").setAttribute("visibility", "hidden");
    for (const id of ["curve-total", "curve-federal", "curve-state"]) {
      byId(id).setAttribute("d", "");
    }
    byId("curve-tangent").setAttribute("visibility", "hidden");
    byId("curve-grid").replaceChildren();
    byId("curve-labels").replaceChildren();
    const curveMessage =
      analysis.curveError?.code === "resource_limit"
        ? "The tax curve is unavailable: the calculation limit was reached."
        : analysis.curveError?.code === "division_by_zero"
          ? "The tax curve is unavailable: the calculation is undefined for a sampled point."
          : analysis.curveError?.code === "unresolved_side"
            ? "The tax curve is unavailable: the selected side could not be determined."
            : analysis.curveError?.code === "unresolved_limit"
              ? "The tax curve is unavailable: the right-hand limit could not be determined."
              : "The tax curve is unavailable for this return.";
    setText("curve-summary", curveMessage);
    setText("curve-error", curveMessage);
    byId("curve-error").hidden = false;
  } else {
    byId("tax-curve").setAttribute("visibility", "visible");
    byId("curve-error").hidden = true;
    setText("curve-error", "");
    renderCurve(
      curvePoints,
      analysis.results,
      gradient,
      inputName,
      analysis.gradientError,
    );
  }
  if (unavailable) {
    byId("sensitivity-list").replaceChildren();
  } else {
    renderSensitivities(analysis.gradients);
  }
  byId("analysis-lab").hidden = false;
  byId("analysis-lab").setAttribute("aria-busy", "false");
}

function renderScenario(nextScenario) {
  byId("tax-year").value = String(nextScenario.year);
  byId("filing-status").value = nextScenario.filingStatus;
  byId("jurisdiction").value = nextScenario.jurisdiction;

  for (const [name, specification] of Object.entries(contract.inputs)) {
    const input = byId(`input-${name}`);
    if (specification.type === "boolean") {
      input.checked = nextScenario.inputs[name];
    } else {
      input.value = String(nextScenario.inputs[name]);
    }
  }
  updateUnsupportedInputs(nextScenario.year, nextScenario.jurisdiction);
  updateExpandableCards(nextScenario);
}

function groupHasValues(nextScenario, groupName) {
  return INPUT_GROUPS[groupName].some(
    (name) => nextScenario.inputs[name] !== contract.inputs[name].default,
  );
}

function updateExpandableCards(nextScenario) {
  const narrowScreen = window.matchMedia("(max-width: 680px)").matches;
  byId("other-income-card").open =
    !narrowScreen || groupHasValues(nextScenario, "other-income-fields");
  byId("advanced-card").open = groupHasValues(nextScenario, "advanced-fields");
}

function readScenario() {
  const inputs = {};
  for (const [name, specification] of Object.entries(contract.inputs)) {
    const input = byId(`input-${name}`);
    if (specification.type === "boolean") {
      inputs[name] = input.checked;
    } else if (specification.type === "choice") {
      inputs[name] = input.value;
    } else {
      if (
        input.validity.badInput ||
        (input.value !== "" && !Number.isFinite(input.valueAsNumber))
      ) {
        throw new BrowserContractError(
          `${specification.label} must be a finite number.`,
        );
      }
      inputs[name] = input.value === "" ? 0 : input.valueAsNumber;
    }
  }
  return {
    year: Number(byId("tax-year").value),
    jurisdiction: byId("jurisdiction").value,
    filingStatus: byId("filing-status").value,
    inputs,
  };
}

function updateUnsupportedInputs(year, jurisdiction) {
  document.querySelectorAll("[data-input-field]").forEach((field) => {
    field.classList.remove("unsupported");
    field.querySelector(".unsupported-message")?.remove();
  });

  const unsupported =
    contract.jurisdictions[jurisdiction].unsupported_inputs[String(year)];
  for (const name of unsupported) {
    const field = document.querySelector(`[data-input-field="${name}"]`);
    field.classList.add("unsupported");
    field.appendChild(
      createTextElement(
        "p",
        "unsupported-message",
        `${contract.inputs[name].label} is not supported for ${contract.jurisdictions[jurisdiction].name} in ${year}. Leave it at zero to calculate.`,
      ),
    );
  }
}

async function loadGraph(year) {
  if (!graphCache.has(year)) {
    const graphPromise = loadVerifiedGraph(contract, year).then((graph) =>
      graphlib.Graph.fromJson(graph),
    );
    graphCache.set(year, graphPromise);
  }
  return graphCache.get(year);
}

function setText(id, value) {
  byId(id).textContent = value;
}

function setOptionalMoney(rowId, valueId, value) {
  const visible = value !== null && Math.abs(value) >= 0.005;
  byId(rowId).hidden = !visible;
  if (visible) setText(valueId, formatCurrency(value));
}

function selectedJurisdiction() {
  return contract.jurisdictions[scenario.jurisdiction];
}

// Reported assumptions beside the return's figures: each one the return
// triggered, as the Python result lists it. Hidden when there are none.
function renderAssumptions(notes, jurisdiction) {
  byId("state-notes").hidden = notes.length === 0;
  setText(
    "state-notes-label",
    jurisdiction.kind === "federal"
      ? "Federal assumptions"
      : `${jurisdiction.name} assumptions`,
  );
  byId("state-notes-list").replaceChildren(
    ...notes.map((note) => {
      const item = document.createElement("li");
      item.textContent = note.text;
      item.setAttribute("data-assumption", note.id);
      return item;
    }),
  );
}

function renderResults(results, elapsedMilliseconds) {
  const jurisdiction = selectedJurisdiction();
  const federalOnly = scenario.jurisdiction === "US";

  setText("result-year", String(scenario.year));
  setText("result-state-context", federalOnly ? "" : ` · ${jurisdiction.name}`);
  setText("total-tax", formatCurrency(results.total_tax));
  setText("federal-tax", formatCurrency(results.federal_total_tax));
  setText(
    "state-tax-label",
    federalOnly ? "No state selected" : jurisdiction.name,
  );
  setText(
    "state-tax",
    federalOnly ? "—" : formatCurrency(results.state_total_tax),
  );
  setText("effective-rate", formatPercent(results.effective_tax_rate));
  setText(
    "federal-effective-rate",
    formatPercent(results.federal_effective_tax_rate),
  );
  setText(
    "state-effective-rate",
    federalOnly ? "—" : formatPercent(results.state_effective_tax_rate),
  );

  setText("federal-agi", formatCurrency(results.federal_adjusted_gross_income));
  setText(
    "federal-taxable-income",
    formatCurrency(results.federal_taxable_income),
  );
  setOptionalMoney(
    "qbi-row",
    "federal-qbi-deduction",
    results.federal_qbi_deduction,
  );

  const stateAgiVisible =
    !federalOnly && results.state_adjusted_gross_income !== null;
  byId("state-agi-row").hidden = !stateAgiVisible;
  if (stateAgiVisible) {
    setText("state-agi-label", `${jurisdiction.name} adjusted gross income`);
    setText("state-agi", formatCurrency(results.state_adjusted_gross_income));
  }
  const stateTaxableVisible =
    !federalOnly && results.state_taxable_income !== null;
  byId("state-taxable-income-row").hidden = !stateTaxableVisible;
  if (stateTaxableVisible) {
    setText(
      "state-taxable-income-label",
      `${jurisdiction.name} taxable income`,
    );
    setText(
      "state-taxable-income",
      formatCurrency(results.state_taxable_income),
    );
  }

  renderAssumptions(results.assumptions ?? [], jurisdiction);

  setText("federal-income-tax", formatCurrency(results.federal_income_tax));
  setOptionalMoney("se-tax-row", "federal-se-tax", results.federal_se_tax);
  setOptionalMoney("niit-row", "federal-niit", results.federal_niit);
  setOptionalMoney(
    "medicare-tax-row",
    "federal-medicare-tax",
    results.federal_additional_medicare_tax,
  );
  setOptionalMoney("amt-row", "federal-amt", results.federal_amt);

  byId("calculation-status").classList.remove("calculating");
  setText(
    "calculation-status",
    `Calculated locally · ${Math.max(1, Math.round(elapsedMilliseconds))} ms`,
  );
  byId("error-banner").hidden = true;
  byId("results-heading").closest(".results-hero").classList.remove("is-stale");
  byId("results-heading")
    .closest(".results-hero")
    .setAttribute("aria-busy", "false");
}

function clearResults() {
  for (const id of [
    "total-tax",
    "federal-tax",
    "state-tax",
    "effective-rate",
    "federal-effective-rate",
    "state-effective-rate",
    "federal-agi",
    "federal-taxable-income",
    "federal-income-tax",
  ]) {
    setText(id, "—");
  }
  document.querySelectorAll(".optional-result").forEach((row) => {
    row.hidden = true;
  });
  const hero = byId("results-heading").closest(".results-hero");
  hero.classList.add("is-stale");
  hero.setAttribute("aria-busy", "false");
  byId("analysis-lab").hidden = true;
  byId("analysis-lab").setAttribute("aria-busy", "false");
  setText("next-dollar-cents", "—");
  setText("next-dollar-federal", "—");
  setText("next-dollar-state", "—");
  setText("next-dollar-total", "—");
}

function showError(error) {
  clearResults();
  byId("error-message").textContent = error.message;
  byId("error-banner").hidden = false;
  byId("calculation-status").classList.remove("calculating");
  setText("calculation-status", "No result calculated");
}

function updateAddressBar() {
  const fragment = serializeScenario(contract, scenario);
  const url = `${window.location.pathname}#${fragment}`;
  window.history.replaceState(null, "", url);
}

function scenarioLocation() {
  return window.location.hash || window.location.search;
}

async function calculate() {
  const sequence = ++calculationSequence;
  byId("calculation-status").classList.add("calculating");
  setText("calculation-status", "Calculating locally…");
  byId("results-heading")
    .closest(".results-hero")
    .setAttribute("aria-busy", "true");
  byId("analysis-lab").setAttribute("aria-busy", "true");

  try {
    scenario = readScenario();
    updateUnsupportedInputs(scenario.year, scenario.jurisdiction);
    const graph = await loadGraph(scenario.year);
    const startedAt = performance.now();
    const analysis = analyzeScenario(graphlib, graph, contract, scenario);
    let curvePoints;
    analysis.curveError = null;
    try {
      curvePoints = sweepScenario(
        graphlib,
        graph,
        contract,
        scenario,
        selectedCurveInput,
      );
    } catch (curveError) {
      analysis.curveError = curveError;
      curvePoints = null;
    }
    if (sequence !== calculationSequence) return;
    renderResults(analysis.results, performance.now() - startedAt);
    renderAnalysis(analysis, curvePoints, selectedCurveInput);
    updateAddressBar();
  } catch (error) {
    if (sequence !== calculationSequence) return;
    showError(
      error instanceof Error ? error : new Error("Unknown calculation error"),
    );
  }
}

function scheduleCalculation() {
  const sequence = ++calculationSequence;
  window.requestAnimationFrame(() => {
    if (sequence === calculationSequence) calculate();
  });
}

// A share link may name a jurisdiction validated for its year but not offered
// in the menu (validated in only some years); refuse it here rather than
// render a select with no matching option.
function parseCalculatorLink(location) {
  const parsed = parseScenario(contract, location);
  if (!isOfferedJurisdiction(contract, parsed.jurisdiction)) {
    throw new UnvalidatedJurisdictionError(
      `${parsed.jurisdiction} is not offered in this calculator`,
      { jurisdiction: parsed.jurisdiction, year: parsed.year },
    );
  }
  return parsed;
}

function coverageSentence() {
  const states = offeredJurisdictions(contract)
    .map((code) => contract.jurisdictions[code])
    .filter((specification) => specification.kind === "state_income_tax")
    .map((specification) => specification.name)
    .sort();
  const listed =
    states.length > 1
      ? `${states.slice(0, -1).join(", ")} and ${states.at(-1)}`
      : states.join("");
  return `The calculator so far covers federal returns, ${listed}, and the states without an income tax, for every year it offers.`;
}

function validatedYearsSentence(jurisdiction, name) {
  const years = contract.supported_years.filter((year) =>
    isValidatedJurisdiction(contract, jurisdiction, year),
  );
  if (years.length === 0) {
    return `The tax model isn’t validated for ${name} yet.`;
  }
  return `The tax model is validated for ${name} only in ${years.join(", ")}, and the calculator offers a state only when every year is validated.`;
}

function showShareLinkNotice(error) {
  const unvalidated = error instanceof UnvalidatedJurisdictionError;
  const name = unvalidated
    ? (contract.jurisdictions[error.jurisdiction]?.name ?? error.jurisdiction)
    : null;
  byId("notice-title").textContent = unvalidated
    ? `${name} isn’t available in this calculator yet.`
    : "This share link couldn’t be opened.";
  byId("notice-message").textContent = unvalidated
    ? `We opened a federal-only return instead. ${coverageSentence()} ${validatedYearsSentence(error.jurisdiction, name)}`
    : `We opened a federal-only return instead. (${error.message})`;
  byId("notice-banner").hidden = false;
}

function showToast(message) {
  const toast = byId("toast");
  window.clearTimeout(toastTimer);
  toast.textContent = message;
  toast.classList.add("visible");
  toastTimer = window.setTimeout(() => toast.classList.remove("visible"), 2200);
}

async function copyShareLink() {
  const url = window.location.href;
  try {
    await navigator.clipboard.writeText(url);
  } catch {
    const textarea = document.createElement("textarea");
    textarea.value = url;
    textarea.style.position = "fixed";
    textarea.style.opacity = "0";
    document.body.appendChild(textarea);
    textarea.select();
    document.execCommand("copy");
    textarea.remove();
  }
  showToast("Scenario link copied");
}

function bindEvents() {
  const form = byId("calculator-form");
  form.addEventListener("input", scheduleCalculation);
  form.addEventListener("change", scheduleCalculation);

  for (const id of ["tax-year", "filing-status", "jurisdiction"]) {
    byId(id).addEventListener("change", scheduleCalculation);
  }

  byId("curve-input").addEventListener("change", (event) => {
    event.stopPropagation();
    selectedCurveInput = event.target.value;
    scheduleCalculation();
  });
  byId("sensitivity-list").addEventListener("click", (event) => {
    const button = event.target.closest("[data-curve-input]");
    if (!button) return;
    selectedCurveInput = button.dataset.curveInput;
    byId("curve-input").value = selectedCurveInput;
    scheduleCalculation();
  });

  byId("share-scenario").addEventListener("click", copyShareLink);
  byId("reset-scenario").addEventListener("click", () => {
    scenario = createDefaultScenario(contract);
    renderScenario(scenario);
    scheduleCalculation();
    showToast("Scenario reset");
  });
  byId("dismiss-notice").addEventListener("click", () => {
    byId("notice-banner").hidden = true;
  });
  byId("dismiss-error").addEventListener("click", () => {
    byId("error-banner").hidden = true;
  });
  window.addEventListener("popstate", () => {
    try {
      scenario = parseCalculatorLink(scenarioLocation());
      renderScenario(scenario);
      scheduleCalculation();
    } catch (error) {
      showError(error);
    }
  });
}

async function main() {
  let invalidShareLink = null;
  try {
    await init();
    contract = await loadBrowserContract();
    populateInterface();
    try {
      scenario = parseCalculatorLink(scenarioLocation());
    } catch (error) {
      invalidShareLink = error;
      scenario = createDefaultScenario(contract);
    }
    renderScenario(scenario);
    bindEvents();
    await calculate();
    if (invalidShareLink) {
      showShareLinkNotice(invalidShareLink);
    }
  } catch (error) {
    showError(
      error instanceof Error ? error : new Error("Initialization failed"),
    );
  } finally {
    byId("loading").classList.add("is-hidden");
  }
}

main();
