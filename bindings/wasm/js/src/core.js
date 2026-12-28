import * as graphlib from "./wasm/graphlib.js";
import {
  BrowserContractError,
  BrowserTaxRuntime,
  isValidatedJurisdiction,
  UnvalidatedJurisdictionError,
  verifyGraphArtifact,
} from "./browser_contract.js";
import { contract, assets } from "./data.js";
export {
  BrowserContractError,
  UnvalidatedJurisdictionError,
} from "./browser_contract.js";

function checkYear(year) {
  if (!contract.supported_years.includes(year)) {
    const expected = `Expected year ${contract.supported_years.join(" or ")}`;
    if (["string", "number", "boolean"].includes(typeof year)) {
      const received = typeof year === "string" ? JSON.stringify(year) : year;
      throw new BrowserContractError(`${expected}. Received ${received}.`);
    }
    throw new BrowserContractError(expected);
  }
}

export function getCoverage(year) {
  checkYear(year);
  const jurisdictions = {};
  for (const [code, spec] of Object.entries(contract.jurisdictions)) {
    if (!spec.validated[year]) continue;
    const statuses = Object.keys(contract.filing_statuses).filter(
      (status) =>
        !spec.refused_statuses[year][status] &&
        !spec.limited_outputs?.[year]?.[status],
    );
    if (statuses.length) jurisdictions[code] = statuses;
  }
  return { year, jurisdictions, inputs: Object.keys(contract.inputs) };
}

export function createEvaluator(read) {
  let initialization;
  const graphs = new Map();

  async function load(year) {
    initialization ??= read(new URL("./wasm/graphlib_bg.wasm", import.meta.url))
      .then((bytes) => graphlib.default({ module_or_path: bytes }))
      .catch((error) => {
        initialization = undefined;
        throw error;
      });
    const [graph, manifest] = assets[year];
    const [text] = await Promise.all([
      Promise.all([read(graph), read(manifest)]).then(([g, m]) =>
        verifyGraphArtifact(contract, year, g, m),
      ),
      initialization,
    ]);
    return graphlib.Graph.fromJson(text);
  }

  return async function evaluateReturn(request) {
    if (
      !request ||
      typeof request !== "object" ||
      ![Object.prototype, null].includes(Object.getPrototypeOf(request))
    ) {
      throw new BrowserContractError(
        "Pass a plain object with a tax year and return inputs",
      );
    }
    const {
      year,
      state = "US",
      filing_status: filingStatus = "single",
      ...inputs
    } = request;
    checkYear(year);
    if (
      typeof state !== "string" ||
      !Object.hasOwn(contract.jurisdictions, state)
    ) {
      throw new BrowserContractError(
        "Expected US or an uppercase two-letter state code",
      );
    }
    if (!isValidatedJurisdiction(contract, state, year)) {
      throw new UnvalidatedJurisdictionError(
        `Unsupported jurisdiction ${state} for ${year}. Check getCoverage(${year}).`,
        { jurisdiction: state, year },
      );
    }
    if (
      typeof filingStatus !== "string" ||
      !Object.hasOwn(contract.filing_statuses, filingStatus)
    ) {
      throw new BrowserContractError(
        `Expected filing_status from ${Object.keys(contract.filing_statuses).join(", ")}`,
      );
    }
    for (const name of Object.keys(inputs)) {
      if (!Object.hasOwn(contract.inputs, name))
        throw new BrowserContractError(`Unsupported input: ${name}`);
    }
    if (inputs.ordinary_dividends < inputs.qualified_dividends) {
      throw new BrowserContractError(
        "ordinary_dividends must include qualified_dividends",
      );
    }
    if (!graphs.has(year)) {
      graphs.set(
        year,
        load(year).catch((error) => {
          graphs.delete(year);
          throw error;
        }),
      );
    }
    const runtime = new BrowserTaxRuntime(
      graphlib,
      await graphs.get(year),
      contract,
      {
        year,
        jurisdiction: state,
        filingStatus,
      },
    );
    try {
      runtime.setInputs(inputs);
      const {
        federal_effective_tax_rate,
        state_effective_tax_rate,
        effective_tax_rate,
        ...result
      } = runtime.evaluate();
      const positive = result.federal_adjusted_gross_income > 0;
      return {
        ...result,
        limitations: [
          "This estimate excludes dependents, age and blindness adjustments, and credits requiring household facts.",
          "State-specific facts and some assumption notices are available only in Python. Check state coverage and local taxes separately.",
        ],
        federal_tax_percent_of_federal_agi: positive
          ? federal_effective_tax_rate
          : null,
        state_tax_percent_of_federal_agi:
          positive && state !== "US" ? state_effective_tax_rate : null,
        total_tax_percent_of_federal_agi: positive ? effective_tax_rate : null,
      };
    } finally {
      runtime.runtime.free();
    }
  };
}
