export class BrowserContractError extends Error {
  constructor(message, { detail = null, cause = null } = {}) {
    super(message);
    this.name = "BrowserContractError";
    this.detail = detail;
    if (cause !== null) {
      this.cause = cause;
      for (const field of ["code", "stage", "node", "operand"]) {
        if (cause[field] !== undefined) this[field] = cause[field];
      }
    }
  }
}

export class UnvalidatedJurisdictionError extends BrowserContractError {
  constructor(message, { jurisdiction, year }) {
    super(message);
    this.name = "UnvalidatedJurisdictionError";
    this.jurisdiction = jurisdiction;
    this.year = year;
  }
}

function requireEntry(collection, key, description) {
  const value = collection[key];
  if (value === undefined) {
    throw new BrowserContractError(`Unsupported ${description}: ${key}`);
  }
  return value;
}

function requireYear(contract, year) {
  if (!contract.supported_years.includes(year)) {
    throw new BrowserContractError(`Unsupported tax year: ${year}`);
  }
  return String(year);
}

function validateInputValue(name, specification, value) {
  if (specification.type === "boolean") {
    if (typeof value !== "boolean") {
      throw new BrowserContractError(`${name} must be true or false`);
    }
    return value;
  }
  if (specification.type === "choice") {
    if (!specification.choices.includes(value)) {
      throw new BrowserContractError(
        `${name} must be one of: ${specification.choices.join(", ")}`,
      );
    }
    return value;
  }
  if (typeof value !== "number" || !Number.isFinite(value)) {
    throw new BrowserContractError(`${name} must be a finite number`);
  }
  if (!specification.allows_negative && value < 0) {
    throw new BrowserContractError(`${name} cannot be negative`);
  }
  return value;
}

function normalizeInputs(contract, suppliedInputs) {
  for (const name of Object.keys(suppliedInputs)) {
    requireEntry(contract.inputs, name, "browser input");
  }

  const values = {};
  for (const [name, specification] of Object.entries(contract.inputs)) {
    const supplied = Object.hasOwn(suppliedInputs, name)
      ? suppliedInputs[name]
      : specification.default;
    values[name] = validateInputValue(name, specification, supplied);
  }

  for (const normalization of contract.normalizations) {
    if (normalization.rule !== "at_least") {
      throw new BrowserContractError(
        `Unknown input normalization: ${normalization.rule}`,
      );
    }
    values[normalization.target] = Math.max(
      values[normalization.target],
      values[normalization.source],
    );
  }
  return values;
}

function setNode(runtime, node, value, context) {
  try {
    runtime.set(node, Number(value));
  } catch (error) {
    throw new BrowserContractError(
      `Browser contract input failed (${context}): ${node}; ${error}`,
      { cause: error },
    );
  }
}

function evaluateNode(runtime, node, context) {
  let value;
  try {
    value = runtime.eval(node);
  } catch (error) {
    throw new BrowserContractError(
      `Browser contract output failed (${context}): ${node}; ${error}`,
      { cause: error },
    );
  }
  if (!Number.isFinite(value)) {
    throw new BrowserContractError(
      `Browser contract output is not finite (${context}): ${node}`,
    );
  }
  return value;
}

function evaluateGradientVector(runtime, outputs, inputGroups, context) {
  const inputNodes = inputGroups.flat();
  const groupLengths = inputGroups.map((nodes) => nodes.length);
  let values;
  try {
    values = Array.from(
      runtime.gradientVector(outputs, inputNodes, groupLengths),
    );
  } catch (error) {
    throw new BrowserContractError(
      `Browser contract gradient failed (${context}): ${error}`,
      { cause: error },
    );
  }
  if (
    values.length !== inputGroups.length ||
    values.some((value) => !Number.isFinite(value))
  ) {
    throw new BrowserContractError(
      `Browser contract gradient is invalid (${context})`,
    );
  }
  return values;
}

// Derived outputs are computed by the exact engine from node values and
// converted once, so they match Python's figures: each named value expands
// to integer-weighted node terms (a missing state total contributes none).
function derivedTerms(name, coefficient, nodes, specifications) {
  if (name in nodes) {
    return nodes[name] ? [[nodes[name], coefficient]] : [];
  }
  const specification = specifications[name];
  if (!specification || specification.formula === "ratio_percent") {
    throw new BrowserContractError(`Derived output cannot be summed: ${name}`);
  }
  const terms = (names, sign) =>
    names.flatMap((value) =>
      derivedTerms(value, coefficient * sign, nodes, specifications),
    );
  if (specification.formula === "subtract") {
    return [
      ...terms([specification.from], 1),
      ...terms(specification.values, -1),
    ];
  }
  if (specification.formula === "sum") {
    return terms(specification.values, 1);
  }
  throw new BrowserContractError(
    `Unknown output formula: ${specification.formula}`,
  );
}

function derivedRequest(specification, nodes, specifications) {
  const linear = (name) => derivedTerms(name, 1, nodes, specifications);
  if (specification.formula === "ratio_percent") {
    return {
      ratio_percent: {
        numerator: linear(specification.numerator),
        denominator: linear(specification.denominator),
      },
    };
  }
  return { linear: linear(specification.name) };
}

export async function loadBrowserContract(url = "browser_contract.json") {
  const response = await fetch(url);
  if (!response.ok) {
    throw new BrowserContractError(
      `Failed to load browser contract: ${response.status}`,
    );
  }
  return response.json();
}

async function sha256(bytes) {
  const digest = new Uint8Array(
    await globalThis.crypto.subtle.digest("SHA-256", bytes),
  );
  return Array.from(digest, (byte) => byte.toString(16).padStart(2, "0")).join(
    "",
  );
}

export async function verifyGraphArtifact(
  contract,
  year,
  graphBytes,
  manifestBytes,
) {
  try {
    const decoder = new TextDecoder("utf-8", { fatal: true });
    const graphText = decoder.decode(graphBytes);
    const { meta } = JSON.parse(graphText);
    const manifest = JSON.parse(decoder.decode(manifestBytes));
    const expected = contract.graph.metadata[requireYear(contract, year)];
    const [graphHash, manifestHash] = await Promise.all([
      sha256(graphBytes),
      sha256(manifestBytes),
    ]);
    if (
      manifest.manifest_version !== 4 ||
      manifest.year !== year ||
      manifest.schema_version !== meta.schema_version ||
      meta.schema_version !== expected.schema_version ||
      meta.schema_version !== 3 ||
      meta.year !== year ||
      manifest.graph_sha256 !== graphHash ||
      expected.sha256 !== graphHash ||
      expected.manifest_sha256 !== manifestHash
    ) {
      throw new Error("metadata does not match graph bytes");
    }
    return graphText;
  } catch (error) {
    throw new BrowserContractError(
      `${year} graph/manifest identity check failed`,
      {
        detail: String(error),
      },
    );
  }
}

export async function loadVerifiedGraph(contract, year) {
  const load = async (template) => {
    const response = await fetch(template.replace("{year}", String(year)));
    if (!response.ok) {
      throw new BrowserContractError(
        `Failed to load the ${year} graph artifact (${response.status})`,
      );
    }
    return response;
  };
  const [graph, manifest] = await Promise.all([
    load(contract.graph.path_template),
    load(contract.graph.manifest_path_template),
  ]);
  return verifyGraphArtifact(
    contract,
    year,
    await graph.arrayBuffer(),
    await manifest.arrayBuffer(),
  );
}

export function validateBrowserContract(contract, graph, year) {
  if (
    contract.schema_version !== 1 ||
    contract.contract_id !== "tenforty-browser-calculator"
  ) {
    throw new BrowserContractError(
      `Unsupported browser contract schema: ${contract.schema_version}`,
    );
  }
  if (
    typeof contract.scope?.summary !== "string" ||
    typeof contract.state_slopes?.available !== "boolean"
  ) {
    throw new BrowserContractError(
      "Browser contract must state its validated scope and state-slope status",
    );
  }
  for (const [code, specification] of Object.entries(contract.jurisdictions)) {
    for (const supportedYear of contract.supported_years) {
      if (
        typeof specification.validated?.[String(supportedYear)] !== "boolean" ||
        typeof specification.refused_statuses?.[String(supportedYear)] !==
          "object" ||
        Object.values(
          specification.refused_statuses[String(supportedYear)],
        ).some(
          (refusal) =>
            typeof refusal?.message !== "string" ||
            typeof refusal?.detail !== "string",
        )
      ) {
        throw new BrowserContractError(
          `Browser contract must say whether ${code} ${supportedYear} is validated`,
        );
      }
    }
  }
  const yearKey = requireYear(contract, year);
  const graphMetadata = JSON.parse(graph.toJson()).meta;
  if (graphMetadata.year !== year) {
    throw new BrowserContractError(
      `Browser contract expected a ${year} graph, received ${graphMetadata.year}`,
    );
  }
  const graphInputs = new Set(graph.inputNames());
  const graphOutputs = new Set(graph.outputNames());
  const missingInputs = [];
  const missingOutputs = [];

  for (const specification of Object.values(contract.inputs)) {
    for (const node of specification.federal_nodes) {
      if (!graphInputs.has(node)) missingInputs.push(node);
    }
  }
  for (const specification of Object.values(contract.derived_inputs)) {
    for (const node of specification.federal_nodes) {
      if (!graphInputs.has(node)) missingInputs.push(node);
    }
  }
  for (const specification of Object.values(contract.outputs)) {
    if (!graphOutputs.has(specification.node)) {
      missingOutputs.push(specification.node);
    }
  }
  for (const jurisdiction of Object.values(contract.jurisdictions)) {
    for (const nodes of Object.values(jurisdiction.input_nodes[yearKey])) {
      for (const node of nodes) {
        if (!graphInputs.has(node)) missingInputs.push(node);
      }
    }
    for (const node of Object.values(jurisdiction.output_nodes[yearKey])) {
      if (!graphOutputs.has(node)) missingOutputs.push(node);
    }
  }

  if (missingInputs.length || missingOutputs.length) {
    const details = [
      ...new Set(missingInputs.map((node) => `missing input ${node}`)),
      ...new Set(missingOutputs.map((node) => `missing output ${node}`)),
    ].join(", ");
    throw new BrowserContractError(
      `Browser contract does not match the ${year} graph: ${details}`,
    );
  }
}

function requireBooleanOption(name, value) {
  if (typeof value !== "boolean") {
    throw new BrowserContractError(
      `${name} must be true or false, not ${JSON.stringify(value)}`,
    );
  }
  return value;
}

export function isValidatedJurisdiction(contract, jurisdiction, year) {
  const specification = contract.jurisdictions[jurisdiction];
  return Boolean(specification?.validated?.[String(year)]);
}

export function requireValidatedJurisdiction(contract, jurisdiction, year) {
  if (isValidatedJurisdiction(contract, jurisdiction, year)) return;
  const reasons =
    contract.jurisdictions[jurisdiction]?.exclusion_reasons?.[String(year)] ??
    [];
  throw new UnvalidatedJurisdictionError(
    `The graph is not yet validated for ${jurisdiction} ${year}` +
      (reasons.length ? ` (${reasons.join(", ")})` : "") +
      `; ${contract.scope.summary}`,
    { jurisdiction, year },
  );
}

export class BrowserTaxRuntime {
  constructor(
    graphlib,
    graph,
    contract,
    { year, jurisdiction, filingStatus, allowUnvalidated = false },
  ) {
    const yearKey = requireYear(contract, year);
    const jurisdictionSpec = requireEntry(
      contract.jurisdictions,
      jurisdiction,
      "jurisdiction",
    );
    requireEntry(contract.filing_statuses, filingStatus, "filing status");
    const refusal =
      jurisdictionSpec.refused_statuses?.[yearKey]?.[filingStatus];
    if (refusal) {
      throw new BrowserContractError(refusal.message, {
        detail: refusal.detail,
      });
    }
    const limited = jurisdictionSpec.limited_outputs?.[yearKey]?.[filingStatus];
    if (limited) {
      const reasons = [...new Set(Object.values(limited).flat())];
      throw new BrowserContractError(
        `Some ${jurisdiction} outputs are limited: ${reasons.join(", ")}`,
      );
    }
    if (!requireBooleanOption("allowUnvalidated", allowUnvalidated)) {
      requireValidatedJurisdiction(contract, jurisdiction, year);
    }
    validateBrowserContract(contract, graph, year);

    this.contract = contract;
    this.yearKey = yearKey;
    this.jurisdiction = jurisdiction;
    this.jurisdictionSpec = jurisdictionSpec;
    this.filingStatus = filingStatus;
    const status = graphlib.FilingStatus.fromString(filingStatus);
    try {
      this.runtime = new graphlib.Runtime(graph, status);
    } finally {
      status.free();
    }
  }

  setInputs(suppliedInputs) {
    const values = normalizeInputs(this.contract, suppliedInputs);
    const requiredFacts =
      this.jurisdictionSpec.required_facts?.[this.yearKey] ?? [];
    const blockedAxes = new Set();
    for (const requirement of requiredFacts) {
      if (
        requirement.unless_standard &&
        values.standard_or_itemized === "Standard"
      ) {
        continue;
      }
      if (requirement.inputs.some((name) => values[name] !== 0)) {
        throw new BrowserContractError(
          `${requirement.description} The browser cannot supply ${requirement.field}.`,
        );
      }
      for (const name of requirement.inputs) blockedAxes.add(name);
    }
    const unsupported = this.jurisdictionSpec.unsupported_inputs[this.yearKey];
    for (const name of unsupported) {
      if (values[name] !== 0 && values[name] !== false) {
        throw new BrowserContractError(
          `${name} is not supported for ${this.jurisdiction}/${this.yearKey}`,
        );
      }
    }

    this.blockedAxes = blockedAxes;
    this.values = values;
    for (const [name, specification] of Object.entries(this.contract.inputs)) {
      const graphValue = specification.encoding
        ? specification.encoding[values[name]]
        : values[name];
      for (const node of specification.federal_nodes) {
        setNode(this.runtime, node, graphValue, `federal ${name}`);
      }
    }
    for (const [name, nodes] of Object.entries(
      this.jurisdictionSpec.input_nodes[this.yearKey],
    )) {
      for (const node of nodes) {
        setNode(
          this.runtime,
          node,
          values[name],
          `${this.jurisdiction} ${name}`,
        );
      }
    }

    for (const [name, specification] of Object.entries(
      this.contract.derived_inputs,
    )) {
      if (specification.rule !== "w2_when_self_employed_non_joint") {
        throw new BrowserContractError(
          `Unknown derived input rule: ${specification.rule}`,
        );
      }
      const value =
        values.self_employment_income !== 0 &&
        this.filingStatus !== "married_joint"
          ? values.w2_income
          : 0;
      for (const node of specification.federal_nodes) {
        setNode(this.runtime, node, value, `derived ${name}`);
      }
    }

    for (const requirement of requiredFacts) {
      if (
        requirement.node &&
        requirement.statuses.includes(this.filingStatus) &&
        this.runtime.eval(requirement.node) >= 0.5
      ) {
        this.values = undefined;
        throw new BrowserContractError(
          `${requirement.description} The browser cannot supply ${requirement.field}.`,
        );
      }
    }
  }

  gradientVectors() {
    if (!this.values) {
      throw new BrowserContractError(
        "Set browser inputs before requesting gradients",
      );
    }
    const inputNames = Object.entries(this.contract.inputs)
      .filter(([, specification]) => specification.type === "money")
      .map(([name]) => name);
    const stateInputNodes = this.jurisdictionSpec.input_nodes[this.yearKey];
    const derivedWageNodes =
      this.values.self_employment_income !== 0 &&
      this.filingStatus !== "married_joint"
        ? this.contract.derived_inputs.schedule_se_ss_wages.federal_nodes
        : [];
    const inputGroups = inputNames.map((name) => [
      ...this.contract.inputs[name].federal_nodes,
      ...(stateInputNodes[name] ?? []),
      ...(name === "w2_income" ? derivedWageNodes : []),
    ]);
    const federalOutput = this.contract.outputs.federal_total_tax.node;
    const stateOutput =
      this.jurisdictionSpec.output_nodes[this.yearKey].state_total_tax;
    const federalValues = evaluateGradientVector(
      this.runtime,
      [federalOutput],
      inputGroups,
      "federal total tax",
    );
    const isStateReturn = this.jurisdiction !== "US";
    const withheld = isStateReturn && !this.contract.state_slopes.available;
    if (withheld) {
      return Object.fromEntries(
        inputNames.map((name, index) => [
          name,
          { federal: federalValues[index], state: null, total: null },
        ]),
      );
    }
    const available = inputNames.filter((name) => !this.blockedAxes.has(name));
    const stateValues = stateOutput
      ? evaluateGradientVector(
          this.runtime,
          [stateOutput],
          inputGroups.filter(
            (_, index) => !this.blockedAxes.has(inputNames[index]),
          ),
          `${this.jurisdiction} total tax`,
        )
      : available.map(() => 0);
    const stateRates = new Map(
      available.map((name, index) => [name, stateValues[index]]),
    );
    return Object.fromEntries(
      inputNames.map((name, index) => {
        const federal = federalValues[index];
        const state = stateRates.get(name) ?? null;
        return [
          name,
          { federal, state, total: state === null ? null : federal + state },
        ];
      }),
    );
  }

  evaluate() {
    const values = {};
    for (const [name, specification] of Object.entries(this.contract.outputs)) {
      values[name] = evaluateNode(this.runtime, specification.node, name);
    }

    const stateOutputs = this.jurisdictionSpec.output_nodes[this.yearKey];
    for (const name of Object.keys(this.contract.state_outputs)) {
      const node = stateOutputs[name];
      values[name] = node
        ? evaluateNode(this.runtime, node, `${this.jurisdiction} ${name}`)
        : name === "state_total_tax"
          ? 0
          : null;
    }

    const nodes = {};
    for (const [name, specification] of Object.entries(this.contract.outputs)) {
      nodes[name] = specification.node;
    }
    for (const name of Object.keys(this.contract.state_outputs)) {
      nodes[name] = stateOutputs[name] ?? null;
    }
    const specifications = Object.fromEntries(
      this.contract.derived_outputs.map((specification) => [
        specification.name,
        specification,
      ]),
    );
    const requests = this.contract.derived_outputs.map((specification) =>
      derivedRequest(specification, nodes, specifications),
    );
    let derived;
    try {
      derived = this.runtime.evalDerived(JSON.stringify(requests));
    } catch (error) {
      throw new BrowserContractError(
        `Browser contract derived outputs failed (${this.jurisdiction}): ${error}`,
        { cause: error },
      );
    }
    this.contract.derived_outputs.forEach((specification, index) => {
      // A ratio over a non-positive denominator reads 0 on the page.
      values[specification.name] = derived[index] ?? 0;
    });
    // Show the federal and state assumptions whose graph line or input activates them.
    const conventions = [
      ...(this.contract.reported_assumptions?.[this.yearKey] ?? []),
      ...(this.jurisdictionSpec.reported_assumptions?.[this.yearKey] ?? []),
    ];
    values.assumptions = conventions
      .filter((convention) => {
        if (convention.forced_itemized) {
          return this.values?.standard_or_itemized === "Itemized";
        }
        if (convention.positive_input) {
          return this.values?.[convention.positive_input] > 0;
        }
        return (
          evaluateNode(
            this.runtime,
            convention.node,
            `${this.jurisdiction} ${convention.id}`,
          ) >= 0.5
        );
      })
      .map((convention) => ({ id: convention.id, text: convention.text }))
      .sort((a, b) => a.id.localeCompare(b.id));
    return values;
  }
}
