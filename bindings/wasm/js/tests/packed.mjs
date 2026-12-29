import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { cpSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { chromium } from "playwright-core";

const dir = mkdtempSync(join(tmpdir(), "tenforty-consumer-"));
const run = (cmd, args) =>
  execFileSync(cmd, args, { cwd: dir, stdio: "inherit" });
try {
  const [pack] = Object.values(
    JSON.parse(
      execFileSync(
        "npm",
        ["pack", "--ignore-scripts", "--json", "--pack-destination", dir],
        { encoding: "utf8" },
      ),
    ),
  );
  assert.ok(pack.files.some((f) => f.path === "dist/THIRD_PARTY_NOTICES"));
  assert.ok(!pack.files.some((f) => /otslib|\.tgz$|\.so$/.test(f.path)));
  assert.deepEqual(
    pack.files.map((f) => f.path).filter((name) => name.endsWith(".json")).sort(),
    [
      "dist/forms/us_tax_graph_2024.json",
      "dist/forms/us_tax_graph_2024.manifest.json",
      "dist/forms/us_tax_graph_2025.json",
      "dist/forms/us_tax_graph_2025.manifest.json",
      "package.json",
    ],
  );
  assert.ok(!pack.files.some((f) => /2026|fixtures|development/.test(f.path)));
  writeFileSync(join(dir, "package.json"), '{"private":true,"type":"module"}');
  run("npm", [
    "install",
    "--offline",
    "--ignore-scripts",
    "--no-audit",
    "--no-fund",
    join(dir, pack.filename),
  ]);
  for (const file of ["consumer.mjs", "consumer.mts"])
    cpSync("tests/" + file, join(dir, file));
  cpSync(
    "../../../crates/tenforty-graph/demo/browser_contract.json",
    join(dir, "contract.json"),
  );
  run(process.execPath, ["consumer.mjs"]);
  run(process.execPath, [
    resolve("node_modules/typescript/bin/tsc"),
    "--noEmit",
    "--module",
    "nodenext",
    "--strict",
    "consumer.mts",
  ]);
  const browser = await chromium.launch({
    executablePath: process.env.CHROME_BIN || "/usr/bin/chromium",
  });
  try {
    const page = await browser.newPage();
    const dist = join(dir, "node_modules/@mmacpherson/tenforty/dist");
    const origin = "http://localhost";
    const requests = [];
    await page.route("**/*", (route) => {
      const request = route.request();
      const url = new URL(request.url());
      requests.push([request.method(), url.origin, url.search, url.pathname]);
      if (url.origin !== origin) return route.abort();
      if (url.pathname === "/")
        return route.fulfill({
          contentType: "text/html",
          body: "<!doctype html>",
        });
      return route.fulfill({ path: join(dist, url.pathname) });
    });
    await page.goto(origin);
    const rejected = await page.evaluate(async () => {
      const api = await import("/browser.js");
      const errors = [];
      for (const call of [
        () => api.getCoverage(2026),
        () => api.evaluateReturn({ year: 2026 }),
        () => api.evaluateReturn({ year: "2026" }),
      ]) {
        try {
          await call();
        } catch (error) {
          if (!(error instanceof api.BrowserContractError)) throw error;
          errors.push(error.message);
        }
      }
      return errors;
    });
    assert.equal(rejected.length, 3);
    assert.ok(rejected.every((message) => /2024 or 2025.*2026/.test(message)));
    assert.ok(!requests.some(([, , , pathname]) => /forms\/|\.wasm$/.test(pathname)));
    const result = await page.evaluate(async () => {
      const { evaluateReturn } = await import("/browser.js");
      return evaluateReturn({ year: 2025, state: "CA", w2_income: 100000 });
    });
    assert.ok(result.total_tax > result.federal_total_tax);
    const va = await page.evaluate(async () => {
      const { evaluateReturn } = await import("/browser.js");
      return evaluateReturn({
        year: 2025,
        state: "VA",
        w2_income: 120000,
        standard_or_itemized: "Itemized",
      });
    });
    assert.ok(
      va.assumptions.some((a) => a.id === "va.itemized_deductions.zero_assumed"),
    );
    assert.ok(
      requests.every(
        ([method, host, query]) =>
          method === "GET" && host === origin && !query,
      ),
    );
    console.log(
      "Installed browser package passed in Chromium",
      pack.size,
      "packed bytes",
    );
  } finally {
    await browser.close();
  }
} finally {
  rmSync(dir, { recursive: true, force: true });
}
