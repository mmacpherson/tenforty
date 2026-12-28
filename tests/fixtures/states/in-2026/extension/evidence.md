# Indiana county and credit evidence for 2026

The independent derivation `aqx-2026-state-in-ext` used the official documents
retrieved on 2026-12-28 without access to the repository or tax software.
Verification checked 50 quotations, 185 hand checks, the source hashes and
a byte-identical rebuild. The two files preserve the original bytes.

* [counties.csv](counties.csv) transcribes the 92 published table rows on
  [CT-40 page 2](https://forms.in.gov/Download.aspx?id=17279).
  SHA-256 `0b5739b0ebb03a6494a8620acaacee7aec8de38f4e0a40367d2fd2d4710aa35d`.
* [cases.csv](cases.csv) contains 638 independently derived rows.
  SHA-256 `c37e46e67dc6c229b61d670dd28c20e76f5df682f09684fd2ba47c340f9daf19`.
  Each row has its own source note, inputs, flags and provisional columns.

## Comparisons

The resident tests compare populated primary amounts, including explicit
zeros, at the entered precision. The [IT-40 booklet](https://forms.in.gov/Download.aspx?id=17336)
page 5 requires whole dollars, rounding halves up. Each CT-40 column is
rounded before adding. The tests exclude raw intermediate products and
the alternative deduction assignments R2 and R3.

* Group a covers the chart and residence controls. AP6 is outside full-year
  county residence and must refuse. Groups b–d cover mixed bank and Treasury
  interest, blindness and ownership in two counties. Groups f–h cover student
  and relative dependents, the unified elderly credit and separate returns.
* Group e lists 442 candidate allocations for 16 households. For each election
  the test takes the lowest applicable line 7 across the independent rows and
  checks the selected columns against an allocation attaining that minimum.
* The published worked examples in the booklet on pages 52–53 supply column
  bases for Jacob and Becca and for Sam and Molly. The latter example uses
  unnamed counties. The test uses counties with those rates and checks only
  the printed bases.
* The 33 rows with provisional federal amounts depend on the [draft Form 1040
  instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf), pages 35
  and 53. The tests identify these cases and compare the marked cells for
  development only. They do not establish readiness.

See the [Indiana readings and scope](../../../../../docs/validation/state-fixtures/in-2026.md).
