import { createEvaluator } from "./core.js";

export {
  getCoverage,
  BrowserContractError,
  UnvalidatedJurisdictionError,
} from "./core.js";
export const evaluateReturn = createEvaluator(async (url) => {
  const response = await fetch(url);
  if (!response.ok)
    throw new Error(
      `Unable to load tenforty asset ${url}: HTTP ${response.status}`,
    );
  return response.arrayBuffer();
});
