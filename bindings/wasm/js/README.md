# @mmacpherson/tenforty

Estimate US federal and state income tax in Node.js or a browser. The package
includes the Rust calculation engine compiled to WebAssembly and the 2024 and
2025 tax graphs. It uses the [browser calculator](https://mmacpherson.github.io/tenforty/)
input set. This is an experimental package for comparing simple scenarios.

**Check the scope first.** Use the [Python library](https://github.com/mmacpherson/tenforty)
for dependents, age or blindness, credit eligibility, separate AMT deductions,
or state-specific facts. This package cannot tell when your household needs
those inputs. It estimates tax before payments and withholding. It cannot
prepare a filing or tell you your refund.

## Try the local package

Use Node 20.6 or later and ES modules. Install the packed file with
`npm install ./mmacpherson-tenforty-2025.15.0-alpha.0.tgz`.

```js
import { evaluateReturn, getCoverage } from "@mmacpherson/tenforty";

console.log(getCoverage(2025).jurisdictions.CA);
const wages = { year: 2025, state: "CA", w2_income: 100_000 };
const before = await evaluateReturn(wages);
const after = await evaluateReturn({ ...wages, w2_income: 110_000 });
console.log(after.total_tax - before.total_tax);
for (const estimate of [before, after]) {
  console.log(estimate.limitations, estimate.assumptions);
}
```

- Supply a numeric year. Omit `state` for federal only, or pass an uppercase
  state code. Filing status defaults to `single`. Use `getCoverage(year)` for
  the filing statuses available by jurisdiction and the supported input keys.
  Some combinations require facts this interface cannot collect and will throw.
- Amounts are dollars. Omitted amounts default to zero. Ordinary dividends
  include qualified dividends. If you enter only qualified dividends, that
  amount also becomes the ordinary total. Supplying a smaller total is an error.
- Read `total_tax`, `federal_total_tax` and `state_total_tax` for the amounts.
  Fields ending in `_percent_of_federal_agi` use federal adjusted gross income.
  They return percentages, or `null` for a nonpositive denominator. The state
  rate is also `null` for a federal-only request.
- Inspect both `limitations` and `assumptions`. The browser reports fewer
  state assumptions than Python. For example, the New York estimate excludes
  city income tax. Read the [state guides](https://github.com/mmacpherson/tenforty/tree/main/docs/states)
  before relying on a comparison.

Node reads the bundled files offline. For a browser, serve the entire `dist/`
directory over HTTPS or localhost and import `./dist/browser.js`. The browser
requests static assets for the selected year. The package sends no return
inputs. Your application controls logging and sharing.

## Build and test from the repository

From `bindings/wasm/js`, run `npm ci`, `npm run build`, then `npm test`.
The build uses the repository's Rust toolchain, wasm32-unknown-unknown target,
make and wasm-pack. Set `CHROME_BIN` to your Chrome or Chromium executable
if it is outside `/usr/bin/chromium`. Tests install the packed archive into an
empty project offline, type-check a TypeScript consumer and run Node and
Chromium against the installed files. Use `npm pack` to create the archive.
