# Replay the 2026 wage cases

Run `make spec-test` and then
`uv run --no-sync pytest tests/wage_replay_2026_test.py --require-graph`
with a graph-enabled development install.

The Haskell test calls the private admission function for all 52 requests.
It compares parsed JSON values so whitespace and object ordering do not
affect the result. Each of the 30 accepted cases must produce the same
graph. The Python test checks the refusal reasons and passes each complete
input set to a fresh Rust runtime. It compares eight wage lines in
[cases.csv](cases.csv) or thirteen lines in the [AMT cases](../form6251-2026/cases.csv) with the tolerance in [the derivation](evidence.md).

## Requests

The 21 wage cases and 23 AMT cases supply box 1 wages and a separate box 5
amount equal to the smaller of wages and $200,000.
The caller confirms all [household facts](evidence.md), all
[exclusions](admission.md) and ordinary treatment. W08 through W21 and A03 through A16 fall
inside the verified bounds. The eight named controls use W12 and change one
part of the request.

- `missing-box5`, `missing-amt`, `missing-method` and `missing-household`
  omit the indicated box, AMT confirmation, method or household confirmations.
- `negative-box5` and `high-box5` move one cent outside the supported interval.
- `box5-zero` and `box5-limit` use $0 and $200,000 for box 5. Both take
  the W12 expected values unchanged.

Claude independently verified these controls on 2026-12-24 UTC.
On [2026 Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf) page 1,
lines 2 and 3 are zero. Subtracting $200,000 from line 4 and flooring at
zero gives zero on line 6 at both endpoints. Lines 7, 11 and 18 are zero
with no railroad compensation or self-employment. No additional tax carries
to Form 1040 line 23. Box 6 withholding affects payments after line 24a.

## Refresh the graph and preparation records

After a deliberate change, run this from the repository root with the
spec built. Review the resulting diff against the sources. The command
sequence regenerates the development graph, its manifest and requests.json.
Expected tax values remain in the independently derived CSV.

```sh
make spec-development
cd tenforty-spec
cabal exec -- ghc-9.12.4 -XGHC2021 -XOverloadedStrings -itest -iforms \
  -e WageReplay2026.writeReplay test/WageReplay2026.hs
```
