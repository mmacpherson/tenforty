// Stage a clean npm distribution from the same wasm-pack build as Pages.
import { execFileSync } from "node:child_process";
import {
  cpSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  rmSync,
  writeFileSync,
} from "node:fs";

import { fileURLToPath } from "node:url";
process.chdir(fileURLToPath(new URL(".", import.meta.url)));
const root = "../../..";
const crate = root + "/crates/tenforty-graph";
const contract = JSON.parse(
  readFileSync(crate + "/demo/browser_contract.json", "utf8"),
);
rmSync("dist", { force: true, recursive: true });
cpSync("src", "dist", { recursive: true });
cpSync(root + "/LICENSE.txt", "dist/LICENSE.txt");
cpSync(crate + "/demo/browser_contract.js", "dist/browser_contract.js");
mkdirSync("dist/forms");
mkdirSync("dist/wasm");
for (const file of ["graphlib.js", "graphlib_bg.wasm", "snippets"]) {
  cpSync(crate + "/pkg/" + file, "dist/wasm/" + file, { recursive: true });
}

// Literal URLs let bundlers locate the artifacts without a Node filesystem shim.
const assets = contract.supported_years.map((year) => {
  const urls = [
    contract.graph.path_template,
    contract.graph.manifest_path_template,
  ].map((template) => {
    const path = template.replace("{year}", year);
    cpSync(root + "/src/tenforty/" + path, "dist/" + path);
    return `new URL("./${path}", import.meta.url)`;
  });
  return `${year}: [${urls.join(", ")}]`;
});
writeFileSync(
  "dist/data.js",
  `export const contract = ${JSON.stringify(contract)};\nexport const assets = {${assets.join(",\n")}};\n`,
);

const union = (values) =>
  values.map((value) => JSON.stringify(value)).join(" | ");
const inputTypes = Object.entries(contract.inputs).map(([name, spec]) => {
  const type = spec.choices
    ? union(spec.choices)
    : { money: "number", boolean: "boolean" }[spec.type];
  if (!type) throw new Error(`Unknown type for ${name}`);
  return `  /** ${spec.description} */\n  ${name}?: ${type};`;
});
const fields = [
  ...Object.keys(contract.outputs),
  ...Object.keys(contract.state_outputs),
  ...contract.derived_outputs
    .filter((spec) => spec.formula !== "ratio_percent")
    .map((spec) => spec.name),
];
writeFileSync(
  "dist/index.d.ts",
  `
export type Year = ${union(contract.supported_years)};
export type FilingStatus = ${union(Object.keys(contract.filing_statuses))};
export interface ReturnInputs {
${inputTypes.join("\n")}
}
export interface TaxReturn extends ReturnInputs {
  year: Year;
  /** US for federal only (default), or an uppercase state code. */
  state?: string;
  filing_status?: FilingStatus;
}
export interface TaxEstimate {
${fields.map((name) => `  ${name}: number${Object.hasOwn(contract.state_outputs, name) && name !== "state_total_tax" ? " | null" : ""};`).join("\n")}
  federal_tax_percent_of_federal_agi: number | null;
  state_tax_percent_of_federal_agi: number | null;
  total_tax_percent_of_federal_agi: number | null;
  limitations: string[];
  assumptions: {id: string; text: string}[];
}
export class BrowserContractError extends Error {
  detail: string | null;
  code?: string;
  stage?: string;
}
export class UnvalidatedJurisdictionError extends BrowserContractError {
  jurisdiction: string;
  year: Year;
}
export function getCoverage(year: Year): {
  year: Year;
  jurisdictions: Partial<Record<string, FilingStatus[]>>;
  inputs: (keyof ReturnInputs)[];
};
export function evaluateReturn(request: TaxReturn): Promise<TaxEstimate>;
`,
);

// Follow RASO's practice of shipping the licenses of the linked WASM crates.
const cargo = (...args) =>
  execFileSync("cargo", args, { cwd: root, encoding: "utf8" });
const target = "wasm32-unknown-unknown";
const flags = ["--locked", "--no-default-features", "--features", "wasm"];
const linked = new Set(
  cargo(
    "tree",
    ...flags,
    "-p",
    "tenforty-graph",
    "--target",
    target,
    "--prefix",
    "none",
    "--edges",
    "normal,no-proc-macro",
    "--format",
    "{p}",
  )
    .trim()
    .split("\n")
    .map((line) => line.split(" ").slice(0, 2).join(" ")),
);
const { packages } = JSON.parse(
  cargo(
    "metadata",
    ...flags,
    "--format-version",
    "1",
    "--filter-platform",
    target,
  ),
);
const notices = [];
for (const pkg of packages) {
  const id = `${pkg.name} v${pkg.version}`;
  if (!linked.delete(id) || pkg.name === "tenforty-graph") continue;
  const dir = pkg.manifest_path.slice(0, -"Cargo.toml".length);
  const licenses = readdirSync(dir)
    .filter((file) => /^license/i.test(file))
    .sort();
  if (!pkg.license || !licenses.length)
    throw new Error(`Missing license for ${id}`);
  notices.push(
    id + " — " + pkg.license,
    ...licenses.map((file) => readFileSync(dir + file, "utf8")),
  );
}
if (linked.size) throw new Error(`Unresolved crates: ${[...linked]}`);
writeFileSync("dist/THIRD_PARTY_NOTICES", notices.join("\n\n"));
