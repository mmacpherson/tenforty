// QA-only structured error conversion; never imported by public browser code.
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { pathToFileURL } from "node:url";
import { resolve } from "node:path";

const directory = resolve(process.argv[2]);
const wasm = await import(pathToFileURL(`${directory}/graphlib.js`));
await wasm.default({ module_or_path: await readFile(`${directory}/graphlib_bg.wasm`) });
for (const [code, stage, node, operand, name, category] of [
  ["unresolved_side", "directional", 7, 4, "GraphDirectionalError", "directional"],
  ["unresolved_limit", "directional", 8, 5, "GraphDirectionalError", "directional"],
  ["division_by_zero", "point", 3, null, "GraphDomainError", "domain"],
  ["resource_limit", "directional", null, null, "GraphResourceError", "resource"],
  ["nonfinite_input", "set", null, null, "GraphInputError", "input"],
  ["replay_mismatch", "replay", null, null, "GraphSolverError", "solver"],
  ["bracket_exhausted", "solve", null, null, "GraphSolverError", "solver"],
  ["invariant_failed", "invariant", null, null, "GraphInputError", "input"],
]) {
  const error = wasm.qa_structured_error(code, stage, node, operand);
  assert.ok(error instanceof Error);
  assert.equal(error.name, name);
  for (const [key, value] of Object.entries({ code, stage, node, operand, category, nameRef: code === "nonfinite_input" ? "qa" : null, field: null, row: null, identifier: null })) {
    const descriptor = Object.getOwnPropertyDescriptor(error, key);
    assert.equal(error[key], value, `${code}:${key}`);
    assert.equal(descriptor.enumerable, true);
    assert.equal(descriptor.writable, false);
    assert.equal(descriptor.configurable, false);
  }
  assert.equal(Object.isFrozen(error.details), true);
  const jsonDescriptor = Object.getOwnPropertyDescriptor(error, "toJSON");
  assert.equal(jsonDescriptor.enumerable, false);
  assert.equal(jsonDescriptor.writable, false);
  assert.equal(jsonDescriptor.configurable, false);
  const first = error.toJSON();
  assert.deepEqual(JSON.parse(JSON.stringify(error)), first);
  assert.deepEqual(Object.keys(first).sort(), ["category", "code", "details", "field", "identifier", "message", "name", "node", "operand", "row", "stage"].sort());
  if (code === "invariant_failed") {
    assert.deepEqual(error.toJSON().details, {left:"9007199254740993", right:"9007199254740992", op:"<="});
  }
  if (code === "bracket_exhausted") {
    assert.equal(error.details.endpoints.length, 2);
    assert.ok(Object.isFrozen(error.details.endpoints));
    assert.ok(Object.isFrozen(error.details.endpoints[0]));
    assert.ok(Object.isFrozen(error.details.endpoints[0].coordinate));
    first.details.endpoints[0].coordinate.n = "changed";
    assert.equal(error.toJSON().details.endpoints[0].coordinate.n, "9999999999999999");
    assert.equal(error.toJSON().details.endpoints[1].coordinate.n, "1");
  }
}
console.log("QA-only WASM structured errors passed.");
