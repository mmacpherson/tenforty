# 2026 Form 8880 evidence

Claude derived the cases independently of tenforty using [Form 8880 and
its instructions](https://www.irs.gov/pub/irs-pdf/f8880.pdf), retrieved
2026-12-24 UTC. Claude checked the table visually and recomputed all 50 cases separately.
The PDF SHA-256 is `a85be44f0743eb3c4df9cb7523b452553275fc6725e6cf9ad28b63c7354a4802`.

**Published table rows.** `line9-table.csv` contains page 1, line 9.
The lower bound is exclusive, the upper bound inclusive. A blank bound
means the interval is open in that direction.

**Published worked example.** Only J07's line 4 amounts come from the
[page 2 example](https://www.irs.gov/pub/irs-pdf/f8880.pdf#page=2).
The couple filed jointly in 2026. The filer's $5,000 distribution that
year counts in both columns. The spouse's $2,000 distribution in 2024,
when they did not file jointly, counts only in column (b). This gives
$5,000 in (a) and $7,000 in (b).

**Independent derivation.** The remaining figures in `cases.csv` use
synthetic inputs, eligible contributors and line 8 income after any
required adjustments. Blank spouse fields mean the return is nonjoint.

- Line 4 in each column adds `shared` to `onlyA` or `onlyB`. For a
  nonjoint return, put all the filer's distributions in `onlyA` and set
  `shared` to zero. Distributions are supplied after exclusions.
- For each contributor, subtract line 4 from the sum of lines 1 and 2,
  floor at zero on line 5 and cap at $2,000 on line 6. Add the two
  line 6 amounts for line 7. Multiply by the table decimal for line 10.
- For line 11, subtract Schedule 3 lines 1, 2, 3, 6d and 6l from Form 1040
  line 18 (page 2, Credit Limit Worksheet). Record zero available credit
  if exhausted. Line 12 is the lesser of lines 10 and 11.
- The fixtures fill intermediate lines even at a stop. All products are
  exact to cents. The form gives no rule for rounding subcent products.
  The reference evaluator uses binary64. Here the arithmetic operands and
  intermediate dollar amounts are below $16,384, with spacing at most
  2^-39 dollars. The 1e-10 dollar tolerance covers fewer than 20 conversions
  and arithmetic steps, including the rate conversion times at most $4,000.
