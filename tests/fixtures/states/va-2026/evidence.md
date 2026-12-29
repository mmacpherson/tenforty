# Virginia 760 resident evidence

Independent derivation `aqx-2026-state-va`, retrieved 2026-12-28 without
repository access or tax software. [Sources and line methods](../../../../docs/validation/state-fixtures/va-2026.md)
cover the Virginia return, Schedule A, Schedule ADJ and both tax methods.
The verified [cases](cases.csv) have SHA-256
`adac04d29621ef19f813816ace57e684589701629a43f2130befd2f5a7068b1b`.
The [193 hand checks](hand_checks.csv) include published examples,
table transcriptions, statutory parameters and independent calculations.
Only H092–H095 are the Virginia published results used directly by the
example tests. The wage and exemption setup realizes the published
worksheet inputs.

Each row uses its stated wage split and interest assignment. In C2,
the primary receives benefits, unemployment and other interest. Splits
marked assumed in the source are facts only for that example. The
married-separate controls assume shared residence. The seven
`CONFLICT_AS_STATED` parent cases cannot support an expectation because
$8,000 exceeds the $5,300 gross income limit in
[Rev. Proc. 2025-32 §4.23](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf).
Use the law-applied rows. Five incompatible elections require refusal.
Three joint breakpoint controls below the filing threshold test the
zero-tax rule only as boundary controls.

[Federal Pub 596](https://www.irs.gov/pub/irs-pdf/p596.pdf), pages 28–39,
and [Pub 915](https://www.irs.gov/pub/irs-pdf/p915.pdf), Worksheet 1, are
final for 2026. Only the 36 cases with `PROV_` cells depend on the
[draft federal Schedule A](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf)
SALT cap and phase-down. Neither binds here. Four are election refusals.
Provisional figures do not establish readiness.

The comparison uses schedule columns for Form 760 lines 16–18, 23, 27
and 28 and worksheet lines 8–10. Refundable and nonrefundable components
listed only for the table method are compared where line 18 and the
election agree across methods. Blank cells are outside the comparison.
Exact amounts are converted once to float per side.

See [investment and retirement transfers](transfers/evidence.md) for the two age and credit elections.
