# A Schedule SE for each spouse on a joint return, 2024 and 2025

Evidence kind: **independent derivation**. 76 rows (38 per year) were derived
from IRS final-edition forms and instructions without access to tenforty code
or output, and checked against 113 hand-worked values, including eight
hand-read Tax Table rows and four Tax Computation Worksheet rows. The
derivation was delivered on 2026-12-24 with its sources, script and hand
checks; this directory carries `cases.csv` cell for cell as delivered. Only
the line endings changed, from CRLF to LF, under the repository's
`.gitattributes` (`* text=auto eol=lf`). As delivered the file's SHA-256 was
`72a1329710ed21141f0646a91271d40ee2f2513e5c0b10b84d5797b64e3bc614`; with LF
endings it is `3d6501b454fad72aa0f7171121db4e8eb3cf579b8c761ba52626671a40316cb4`.

## Sources (all final editions, from `https://www.irs.gov/pub/irs-prior/`)

- [Schedule SE](https://www.irs.gov/pub/irs-prior/f1040sse--2025.pdf) and its
  [instructions](https://www.irs.gov/pub/irs-prior/i1040sse--2025.pdf), 2024 and
  2025, p. 2-3 "Joint Returns": "If both spouses have self-employment income,
  each must file a separate Schedule SE."
- Schedule 1, Schedule 2 and Form 1040 with the
  [Form 1040 instructions](https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf)
  (Tax Table and Tax Computation Worksheet, Section B).
- [Form 8959](https://www.irs.gov/pub/irs-prior/f8959--2025.pdf) and its
  instructions: line 8 combines both spouses' Schedules SE.
- [Form 8995](https://www.irs.gov/pub/irs-prior/f8995--2025.pdf) and its
  instructions: each spouse's business on its own line 1 row, net of that
  spouse's deductible part of self-employment tax; line 16 carries a net loss
  forward. At or below 383,900 (2024) / 394,600 (2025) taxable income before the
  deduction Form 8995 applies; above it Form 8995-A.
- Form 6251, as an AMT screen only.

Each year uses its own figures; the 2024 URLs are the same with `--2024`.

## Inputs and conventions

- Each spouse's W-2 box 1 (Form 1040 line 1a), box 3 plus box 7 (that spouse's
  own Schedule SE line 8a) and box 5 (Form 8959 line 1), and each spouse's
  Schedule C line 31 profit.
- No farm, church, optional-method, tips, RRTA, dependents or credits. Neither
  spouse is 65 or older or blind.
- No rounding at any intermediate line; Tax Table lines are whole dollars.
- A spouse whose line 4c is under $400 stops there: lines 12 and 13 are 0 and
  the lines after 4c are blank.
- Rows marked `form_8995a_required=yes` stop at Schedule SE, AGI, Form 8995
  line 11, Form 8959 and Schedule 2: every other Form 8995 line, the deduction,
  taxable income and tax are blank.
- In rows i1 and i2, box 5 differs from box 1.

## How the test compares

`tests/joint_per_spouse_se_test.py` compares every non-blank line the graph has
a node for within 1e-8 dollars: the forms carry exact figures and the graph
evaluates exactly, so the only difference is the binary64 result. Lines the
graph has no node for are listed in the test. Where box 5 differs from box 1,
the lines that read box 5 are not comparable: tenforty reads household box 1
there and records it. Two departures that reach no tax are pinned in
`_graph_shows`: Schedule SE lines 4a and 4c on a business loss (the graph is
wrong on those two lines), and Form 8995 line 11 below zero (the graph's node
is Form 1040 line 15, which floors at zero).
