# WASM tax calculator

The browser calculator runs the Rust graph runtime entirely in WebAssembly; tax
data does not leave the browser. Start with the [walkthrough](https://mmacpherson.github.io/tenforty/) or open the
[calculator](https://mmacpherson.github.io/tenforty/calculator.html) directly.
Existing scenario links at the site root open the calculator with the same inputs.

The checked-in [browser calculator contract](../../../docs/browser-calculator-contract.md)
defines the supported years, jurisdictions, public inputs and outputs, graph
provenance, error behavior, and current limitations. The UI renders public
concepts from that contract rather than graph-node names. Share links serialize
the same public scenario passed to the calculator boundary in the URL fragment,
which browsers do not send to the hosting server.

The calculator offers federal-only returns and states validated for both
2024 and 2025. The State menu lists the supported jurisdictions. Below the
estimate, the chart places the current return on a federal/state/combined tax curve,
draws a planning slope, and decomposes
selected next-dollar sensitivities from a grouped autodiff vector. State and
combined slopes are shown on state returns. Effective rates remain separate from these local effects, and
qualified-dividend sensitivity is labeled as a reclassification.

The chart computes slopes in floating point and can differ from Python at ties.
The calculator evaluates on the exact engine, but its `solve` (find the income
for a target tax) stays on the float solver for this release, unlike the
Python `solve_for_income`, which solves exactly.

Build and serve it locally with:

```console
make wasm-serve
```

The Pages workflow builds a self-contained artifact and validates the generated
WASM tax engine, browser calculation boundary, share-link round trips, resolved
graphs, and pinned Python scenarios on every relevant pull request. It deploys
only from `main`. GitHub Pages must be enabled for the repository with **GitHub
Actions** selected as its publishing source; the workflow token cannot enable a
Pages site itself.
