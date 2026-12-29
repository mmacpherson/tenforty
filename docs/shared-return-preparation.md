# Shared graph return preparation

Design proposal for Python, Node and the browser. The first milestone runs in
tests. A public switch needs separate review for each consumer.

A New York wage estimate can agree to the cent across two clients while only
one tells the household that city tax is excluded. A useful comparison must
check what the client understood, what it assumed and when it refused a
return, alongside the figures. The same questions apply to both sides of a
what-if calculation.

## What each layer owns

| Layer | Responsibility |
| --- | --- |
| Haskell forms | Define concepts, units, availability, conditions, line bindings and policy evidence. Emit the graph and manifest together. |
| Rust | Verify the pair, interpret policies, prepare the row, check requirements and invariants, and collect result fields, disclosures and structured errors. |
| Python | Preserve the keyword API, model coercion, backend selection, dataframe expansion, row error policy and exception translation. Keep OTS orchestration independent. |
| JavaScript and Pages | Load verified artifacts, expose types and available operations, translate input names and render the returned disclosures and limitations. |

Clients can offer different subsets. Advertise the subset and reject a supplied
field the client cannot honor. Apply the
[same projection rule](../src/tenforty/state_facts.py) to one row or many.
Require a row for the supplied state, a valid field for every matching year,
and at least one matching row with an applicable filing status. A single
return with an inapplicable field therefore fails. In a mixed batch, project
the field only into applicable rows. Never copy one row's presence flags to
another.

## Reuse the existing declarations

Start from [Obligation.hs](../tenforty-spec/src/TenForty/Obligation.hs)
and [Compile/Manifest.hs](../tenforty-spec/src/TenForty/Compile/Manifest.hs).
The graph already carries the calculation policy. The manifest preserves
additional public meaning. For example, a boolean baseline and a silent
boolean baseline can compile to the same graph operation. A disclosure
decision needs the manifest's original variant, citation and rationale.

Use a private, typed reader shared by the Python and WASM builds. Keep it
independent of the Python solver transport. Reuse [FactUnit and FactSpec](../crates/tenforty-graph/src/fact.rs),
the [graph loader](../crates/tenforty-graph/src/graph.rs) and the existing
[state binding](../crates/tenforty-graph/src/exact_runtime/solver/ms_natural.rs)
behavior. Extract that logic into a common module. Despite the historical
module name, [the solver](../crates/tenforty-graph/src/exact_runtime/solver/qa.rs)
already passes it the authenticated form for the requested jurisdiction.
Keep the existing on-disk formats while they express the requirements.

### Checks at three different times

1. **Build.** Use distinct types for dollar amounts, counts and booleans.
   Match every policy variant explicitly in Rust. Generate identifiers or
   check their mappings against the declarations during regeneration. A new
   variant must require an explicit handling decision. Include a negative
   build or generation test for a mismatched unit.
2. **Load.** Authenticate graph and manifest against the bundled identities
   for the requested year. Validate schema versions, uniqueness and ownership
   of the form, public field and target node, units, whole-dollar constraints
   and the exact set of active statuses. Resolve references once. Verify
   each presence flag, condition line, planning exemption and input concept.
   Reject unsupported policy variants and dangling or foreign references.
   Verify the manifest's projected absence behavior against the graph.
   Cache only a fully verified pair, with existing resource limits.
3. **Request.** Check the operation, scope, status, value domain and supplied
   facts. Derive the active obligations from the verified pair. Preserve
   explicit zero and false. For optional state facts, Python's
   `StateFacts.supplied()` treats `None` as omitted. Map nullable state
   fields to this same behavior in the shared request. Reject null on a
   nonnullable amount. Test null, omission, zero and false separately. Reject invalid amounts, unknown keys and duplicate
   bindings. Keep the user's values separate from derived inputs and the
   decisions made in their absence.

Rust can exhaustively match a policy enum. Only the loader can tell whether
a particular year's JSON references a valid node. Only the actual return
can tell whether a line-conditional obligation is active.

### Model availability separately from absence

For each (year, form, field, filing status), look up the manifest policy by
status after mapping its public spelling to the graph's filing-status enum.
An active field must have **exactly one** policy in each artifact. An inactive
field has no entry in either. Check equality of the two status sets before
using any default. Requiring five policies on every field would reject
valid spouse-only declarations.

| Example | What must survive preparation |
| --- | --- |
| Ohio joint qualifying-income flag | Missing requires a fact. Explicit false answers the question. Other statuses do not inherit the joint requirement. |
| Indiana county | A count needs its value checked against the applicable domain. Zero and omission are different requests. |
| Pennsylvania state wages | Bind the presence node from whether the caller supplied the amount, even when the amount is zero. |
| New Jersey retirement facts | Evaluate line-conditional tax requirements separately from planning requirements and their output exemptions. |
| Mississippi Head of Family | Preserve the declared baseline and its reporting policy. Changing that policy is a separate product decision. |
| Federal assumptions and the child tax credit count bound | Report each `federal.reported_when` record where its condition holds: positive wages for Form 8959, positive dependents with no CTC count for Schedule 8812, an explicit 0 counting as a CTC count. Refuse a CTC count above the dependents, from `federal.invariants`, as a request validation error with no field, before any derivation. |
| State assumptions read from the request, such as New York 414(h) contributions | Report each `reported_when` record (manifest version 4) where its closed condition holds: the caller forced itemizing, a normalized concept is nonzero, a public field was supplied, a state fact was supplied (0 included), or a Boolean state fact is explicitly true. City notices hold on every return. |
| Bound facts, such as New York dependents | Leave a public field the caller omitted to the fact's absence policy, and write a 0 or false the caller passed. A derived count, such as Arizona's under-17 children, is never the caller's own value. |

A presence node may be a dedicated writable boolean fact. Check its declared
link, owning form, type and statuses. A boolean in the same form with matching
statuses is insufficient evidence of identity. Keep the verified declaration
as the authority for the link.

## Preparing one row

A binding passes a year, jurisdiction, filing status, operation and supplied
natural fields. Rust resolves field names using the verified declarations.
The caller cannot override node addresses, validation scope or missing-fact
rules. Generated TypeScript types and Python discovery data can expose this
same vocabulary. Keep raw graph APIs separate.

Retain exact decimal ingress and derived operations as described in the
[exact runtime contract](exact-solver-runtime.md). Keep a record of which
values were supplied, defaulted or derived. Apply status and input checks
before evaluating dependent lines, then check conditional requirements and
invariants before exposing a result. Preserve error precedence and work
budgets. Planning must rebuild affected inputs at each trial and check every
reported answer and step endpoint. Retain exact solver replay.

Return stable assumption IDs, applied values, input paths, jurisdiction and
explanations. Compare IDs and structured content before rendering. Include
the field, stage and reason on failure. Treat unavailable figures, unknown
eligibility and true zero as distinct outcomes. Compare rates only after
checking the denominator and units. The Python taxable-income rate and a
browser percentage of federal AGI answer different questions.

## Rollout

- Run the same synthetic requests through installed Python and packed
  JavaScript clients. Check both coverage directions, including explicit
  refusals. Prove dropped cases, duplicate rows, wrong artifacts and missing
  disclosures fail the comparison.
- Pair the five state examples above with published or independently
  derived fixtures for each supported year. Cite the rule behind each
  missing-fact decision as well as the expected values. Resolve disagreements
  with primary sources before the public switch.
- Run a private reader on both published graph years. Exercise omitted, zero,
  false and active values and mutate each kind of invalid binding. Compare
  proposed Rust preparation with Python while Python still determines the
  public result. Start with the examples above and federal dependent counts.
- Expand across all supported forms and batch shapes. Verify OTS-only
  installations still serve historical requests without loading Rust.
  Exercise graph-only failures, explicit OTS selection and mixed-year
  batches. Backend availability and the list of public tax years remain
  separate decisions.
- Switch consumers in focused changes after all differences are explained,
  independently reviewed and accepted. Check installed wheels, the packed
  Node and browser clients, release-build latency and memory, and the
  [evidence and regression requirements](contributor-standards.md). Treat
  solver and derivative adoption as a separate change. Revert an activation
  to roll it back. Never silently reroute a refusal.

Agreement between engines is a regression check. Establish expected tax
from independent sources before changing either side of a discrepancy.
