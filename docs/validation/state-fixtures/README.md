# Independent state fixture evidence

The attached records preserve the blind derivations from session `1b251ce6`,
2026-09-30, previously kept only in the author's scratch directory. They were
derived from official publications independently of tenforty. This archive
does not recalculate or change those original expected tax values. The NJ/VA
record is a separate fresh-context blind derivation from 2026-10-02; it replaces
nine legacy state expectations that omitted mandatory personal exemptions.
Their inputs and federal expectations are unchanged.

| Tests | Evidence kind | Derivation / source locations |
| --- | --- | --- |
| New CA whole returns | Independent derivation, including table lookups | [CA 2024](CA-2024.md) |
| New MS whole returns | Independent derivation | [MS 2024–2025](MS-2024-2025.md) |
| OR 2024–2025 subtraction, regular exemption credit, charts and all 1,004 tax-table rows | Independent state derivations (Sol and fresh Astra review), with stipulated eligible federal liabilities; published table rows | [OR 2024–2025](OR-2024-2025.md), with links to the original archive, errata, and Astra’s thirteen-value/rounding records |
| New VT whole returns | Independent derivation, including table lookups | [VT 2024–2025](VT-2024-2025.md) |
| VT Line 5 exemption returns, 16 wage-only cases incl. MFS/QW/dependents (b72.19) | Independent derivation, including table lookups; second blind deriver, 2026-10-07 | Same VT record, second section |
| VT parameter assertions | Published table rows / instruction amounts | Same VT record; parameters are not whole-return examples |
| New WI whole returns | Independent derivation, including table lookups | [WI 2024–2025](WI-2024-2025.md) |
| WI Smiths, taxable income $28,653 | Published worked example | Same WI record; distinguish the derived $28,650 midpoint check |
| WI MFS edges | Published schedule amounts; adjacent deltas are structural checks | Same WI record |
| MO chart examples, taxable incomes $3,090 and $12,000 | Published worked examples | [MO 2024–2025](MO-2024-2025.md) |
| MO whole returns | Independent derivation | Same MO record |
| MO line 13 federal tax deduction (bands, CTC/EIC, caps) | Independent derivation, with IRS Tax Table / EIC Table rows | Same MO record, b72.18 section |
| LA 2024 line 10, in-table W-2 cases (x08) | Published table rows; **not blind** | [LA 2024](LA-2024.md) |
| LA 2024 line 10, above-table cases (x08) | Unverified legacy: continuation rule plus rounding, derived non-blind | Same LA record |
| NJ 2026 private resident graph, 380 original cases, 720 Worksheet D rows, 300 retirement cases and 55 bulletin figures | Independent derivations and published examples. 50 provisional federal EIC cases, three state-only checks in the original set, 16 superseded and one bulletin conflict | [NJ 2026](nj-2026.md) |
| Virginia 2026 private resident graph | Independent schedule derivation and published Form 760 examples | [Virginia 2026](va-2026.md) |
| NJ 2024–2025 retirement exclusions (lines 28a–28c, Worksheet D), 19 returns per year, plus 6 band-edge returns in cents, in `tests/nj_retirement_exclusion_test.py` | Independent derivation; blind Claude subagent, 2026-12-20, official NJ-1040 booklets and forms only; Tax Table rows are published table rows. The band-edge returns are an independent derivation under a stated convention (cents above $100,000.00 and $125,000.00 enter the next band) | [NJ retirement exclusion 2024–2025](../derivations/nj-retirement-exclusion-2024-2025.md) |
| NJ/VA 2024–2025, nine wage-only returns | Independent derivation; official PDFs only, no repository access or software output | [NJ/VA 2024–2025](NJ-VA-2024-2025.md) |
| KS 2024–2025, sixteen wage-only returns | Independent derivation with published table rows (≤$100k) or the Tax Computation Worksheet; blind, 2026-10-07 | [KS 2024–2025](KS-2024-2025.md) |
| MD 2024–2025, twenty wage-only returns and Chart 10A rows | Independent derivation (blind, 2026-10-07); Chart 10A rows are published table rows | [MD 2024–2025](MD-2024-2025.md) |
| ME 2024–2025, eighteen wage-only returns (b72.36, 2026-10-07; the five legacy ME rows keep only their federal checks, as unverified legacy) | Independent derivation; line 20 below $100k is a published table row (either method is legal) | [ME 2024–2025](ME-2024-2025.md) |
| ME 2024–2025 Form 1040ME lines 16–24 with age and blind boxes, both phase-outs and negative line 19, 308 wage-only returns (`tests/me_standard_deduction_fixture_test.py`) | Independent derivation; blind Claude subagent, 2026-12-24, Maine Revenue Services and IRS PDFs only; line 20 is a published table row below $100,000 and the published rate schedule above | [ME standard deduction 2024–2025](../../../tests/fixtures/me-standard-deduction/evidence.md) |
| IN 2026 private IT-40 and CT-40 | Published county chart, worked examples and independent derivations with provisional federal transfers | [Indiana 2026](in-2026.md) |
| IN 2024–2025, sixteen wage-only returns | Independent derivation; Indiana DOR PDFs only, no repository access or software output (2026-10-07) | [IN 2024–2025](IN-2024-2025.md) |
| HI 2024–2025, fourteen wage-only returns (b72.33) | Independent derivation of taxable income; tax from published table rows below $100,000 and the statutory schedule above. Blind deriver used official PDFs only | [HI 2024–2025](HI-2024-2025.md) |
| CO 2024–2025, 26 returns pinned | Independent derivation; blind Claude subagent, 2026-11-03, official sources only (b72.12) | [CO 2024–2025](CO-2024-2025.md) |
| GA 2024–2025, 22 returns pinned | Independent derivation; blind Claude subagent, 2026-11-03, official sources only (b72.12) | [GA 2024–2025](GA-2024-2025.md) |
| IL 2024–2025, 24 returns pinned | Independent derivation; blind Claude subagent, 2026-11-03, official sources only (b72.12) | [IL 2024–2025](IL-2024-2025.md) |
| NC 2024–2025, 46 returns pinned | Independent derivation; blind Claude subagent, 2026-11-03, official sources only (b72.12) | [NC 2024–2025](NC-2024-2025.md) |
| OH 2024–2025, 32 returns pinned | Independent derivation; blind Claude subagent, 2026-11-03, official sources only (b72.12) | [OH 2024–2025](OH-2024-2025.md) |
| AL 2024–2025, 22 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [AL 2024–2025](AL-2024-2025.md) |
| AR 2024–2025, 24 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [AR 2024–2025](AR-2024-2025.md) |
| AZ 2024–2025, 15 returns pinned, 6 unpinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [AZ 2024–2025](AZ-2024-2025.md) |
| CA 2024–2025, 21 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [CA 2024–2025](CA-2024-2025.md) |
| CT 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [CT 2024–2025](CT-2024-2025.md) |
| DC 2024–2025, 20 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [DC 2024–2025](DC-2024-2025.md) |
| DE 2024–2025, 20 returns pinned, 2 unpinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [DE 2024–2025](DE-2024-2025.md) |
| IA 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [IA 2024–2025](IA-2024-2025.md) |
| ID 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [ID 2024–2025](ID-2024-2025.md) |
| KY 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [KY 2024–2025](KY-2024-2025.md) |
| MI 2024–2025, 16 returns pinned, 2 unpinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [MI 2024–2025](MI-2024-2025.md) |
| MN 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [MN 2024–2025](MN-2024-2025.md) |
| MT 2024–2025, 22 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [MT 2024–2025](MT-2024-2025.md) |
| ND 2024–2025, 20 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [ND 2024–2025](ND-2024-2025.md) |
| NE 2024–2025, 20 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [NE 2024–2025](NE-2024-2025.md) |
| NM 2024–2025, 20 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [NM 2024–2025](NM-2024-2025.md) |
| NY 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [NY 2024–2025](NY-2024-2025.md) |
| OK 2024–2025, 16 returns pinned, 2 unpinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [OK 2024–2025](OK-2024-2025.md) |
| PA 2024–2025, 20 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [PA 2024–2025](PA-2024-2025.md) |
| RI 2024–2025, 20 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [RI 2024–2025](RI-2024-2025.md) |
| SC 2024–2025, 18 returns pinned, 2 unpinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [SC 2024–2025](SC-2024-2025.md) |
| UT 2024–2025, 18 returns pinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [UT 2024–2025](UT-2024-2025.md) |
| WV 2024–2025, 20 returns pinned, 2 unpinned | Independent derivation; blind Claude subagent, 2026-11-11, official sources only (b72.12 batch 2) | [WV 2024–2025](WV-2024-2025.md) |

For the two VA joint cases, wages are attributed entirely to the primary filer,
so the official Spouse Tax Adjustment is zero; the fixtures state that with
`state_facts.VA(spouse_virginia_adjusted_gross_income=0)`. The graph now uses
official Form 760 line numbers and computes the Spouse Tax Adjustment from that
fact (tenforty-b72.37); `state_total_tax` is line 18. VA permits either the
table or schedule; these expectations use the rounded schedule, which the graph
now computes in whole dollars (tenforty-b72.42).

A whole-return answer obtained by subtracting deductions/exemptions and then
looking up a table row is **not** an official worked example. The source supplies
the rules, but the deriver supplies the scenario and arithmetic. Likewise, a
printed tax amount does not certify our orchestration of the rest of the return.

The per-case comments retain intermediate values and precision assumptions.
Known xfails are evidence of remaining defects, not passing legal validation.
An unverified legacy label means independence has not been established; it does
not assert that the original author used tenforty. Existing regression snapshots
must not be promoted to tax-law evidence. The wider fixture audit remains open.

Never generate or repair expected tax amounts by running tenforty, either
backend, generated graphs, or implementation tax tables. Check the independent
answer against the implementation only after the answer has been established.
Backend agreement and finite differences are separately useful structural tests,
not independent value oracles. The repository policy is in `AGENTS.md`.

## Prepared itemized deductions and mixed-income evidence

The NC and Maine [prepared deduction derivations](../derivations/nc-me-itemized-2024-2025.md)
cover both years, NC's independent election, and Maine's federal eligibility and
phaseout. Maryland's 2025 Comptroller alert, examples 1 and 2 on pp. 4–5,
provides published deduction values for single and joint filers on both sides
of the state election. All are exercised in `tests/state_itemized_deductions_test.py`.

The MD and ME [mixed-income derivation](../derivations/md-me-all-status-mixed-gain-2024-2025.md)
covers ordinary long-term gains with wages in all five filing statuses.
[Published Maine table rows](../derivations/me-mixed-gain-table-2024-2025.md)
supply the second permitted outcome where applicable. The [Single supplement](../derivations/md-me-mixed-gain-2024-2025.md)
exercises Maine worksheet ratios of exactly one half. The records distinguish
the state precredit tax line from credits and Maryland local tax. MD 2025
remains outside auto scope for Form 502CG (`tenforty-jusn`); NC MFS is
unavailable because its spouse election is not representable (`tenforty-nbkr`).

The NC [mixed wage/gain supplement](../derivations/nc-mixed-gain-status-2024-2025.md)
adds jointly filing taxpayers, qualifying surviving spouses and heads of household.
Together with the archived Single case it exercises ordinary mixed income in
each filing status admitted on the natural graph surface.
