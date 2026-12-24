# Joint wages in 2026

Independent derivation by Claude from the IRS sources retrieved 2026-12-24
UTC. The household makes the [wage confirmations](../wages-2026/admission.md)
for the joint return. Both spouses are under 65, sighted, cannot be claimed
and have exactly one W-2 each. Admission requires each W-2
amount to be in whole cents. The graph rounds each combined sum to
the nearest cent solely to remove floating-point noise from addition.
This implements no tax rounding rule.

- [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf) pages 1–2.
  Add both box 1 amounts for lines 1a and 11a. Deduct $32,200 for line
  12e and floor line 15 at zero.
- [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf) pages
  2–14. Below $100,000 use the joint Tax Table column. From $100,000
  use Section B of the worksheet. The notes give the formula or row.
  The EIC Table joint footnote and [Rev. Proc. 2025-32 §4.06](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
  exclude the zero-child credit at $26,820 and above.
- A columns follow [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf)
  page 1. Line 1a is the standard deduction. Line 1b keeps the sign.
  Adding back line 2a restores wages on line 4. Subtract the joint
  $140,200 exemption, floor at zero and multiply by 26% for lines 7
  and 9. Subtract regular tax and floor at zero for line 11 and Form
  1040 line 17.
- M columns follow [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf)
  page 1. Line 4 combines both box 5 amounts. Subtract $250,000 and
  floor at zero for line 6. Multiply by 0.9% for line 7. One employer
  may withhold above $200,000 in J22 and J23. That affects payments
  on line 25c. Where line 7 is zero, total tax is line 16 plus line 17.

For the separate wiring check, change J26's second box 5 to J27's.
The extra cent over the threshold adds $0.00009 on Form 8959 line 7.
With no RRTA compensation, line 12 carries that amount through
[Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) lines 17b,
17d, 20 and 21 to Form 1040 line 23. Line 24a rises by the same amount.
This probe runs directly on the graph. Admission still refuses J27.

The $250,000 combined box 1 ceiling limits this test. J01 and J21
fall outside the wage interval. J27 exceeds the Medicare wage limit
and leaves lines 17 and 24a blank. The ordinary method is explicit.
The tests allow $0.00000001 for floating-point arithmetic and preserve
unrounded worksheet products. The 2026 Form 1040 and Form 6251
instructions remain in draft.

## Joint line 16 cases

- J01 — L16 Tax Table row 0 to 5 joint
- J02 — L16 Tax Table row 0 to 5 joint
- J03 — L16 Tax Table row 0 to 5 joint
- J04 — L16 Tax Table row 0 to 5 joint
- J05 — L16 Tax Table row 0 to 5 joint
- J06 — L16 Tax Table row 0 to 5 joint
- J07 — L16 Tax Table row 99950 to 100000 joint
- J08 — L16 worksheet Section B row not over 100800: x 0.12 - 496
- J09 — L16 worksheet Section B row not over 100800: x 0.12 - 496
- J10 — L16 worksheet Section B row not over 100800: x 0.12 - 496
- J11 — L16 worksheet Section B row not over 100800: x 0.12 - 496
- J12 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J13 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J14 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J15 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J16 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J17 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J18 — L16 worksheet Section B row not over 403550: x 0.24 - 14804
- J19 — L16 worksheet Section B row not over 403550: x 0.24 - 14804
- J20 — L16 worksheet Section B row not over 403550: x 0.24 - 14804
- J21 — L16 worksheet Section B row not over 403550: x 0.24 - 14804
- J22 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J23 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J24 — L16 Tax Table row 67800 to 67850 joint
- J25 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J26 — L16 worksheet Section B row not over 211400: x 0.22 - 10576
- J27 — L16 worksheet Section B row not over 211400: x 0.22 - 10576

## Replaying the private graph

From a built spec checkout, regenerate the development graph and its input and
refusal records with the following command. It leaves cases.csv unchanged.

```sh
make spec-development
cd tenforty-spec
cabal exec -- ghc-9.12.4 -XGHC2021 -XOverloadedStrings -itest -iforms \
  -e JointWagesSpec2026.writeJoint test/JointWagesSpec2026.hs
```

Run `make spec-test` and
`uv run --no-sync pytest tests/joint_wages_2026_test.py --require-graph`
from the repository root. Both tests compare 20 fields per admitted
household with the independent CSV at an absolute tolerance of $0.00000001.

The Rust test also changes the second box 5 on J26 to J27's amount in
the raw graph. This tests wiring outside admission. With no railroad or
self-employment income, the extra $0.00009 on Form 8959 line 7 reaches
line 12, Schedule 2 line 17b and Form 1040 line 23. The change in total
tax must equal J27's independently derived line 7. J27 itself is refused.
