import { readFile } from "node:fs/promises";
import { createEvaluator } from "./core.js";

export {
  getCoverage,
  BrowserContractError,
  UnvalidatedJurisdictionError,
} from "./core.js";
export const evaluateReturn = createEvaluator(readFile);
