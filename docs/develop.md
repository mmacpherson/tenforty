# Developing `tenforty`

This document provides an overview of the development process, architecture, and
guidelines for contributing to the `tenforty` package. `tenforty` is a
[Cython](https://cython.org)-based package that wraps the  [Open Tax
Solver](https://opentaxsolver.sourceforge.net/) (OTS) open source package for
calculating US taxes.


## Architecture Overview

`tenforty` is organized in three distinct layers:

1. The innermost layer is the Cython interface to the OTS. As it's distributed,
   OTS consists of several binary executables, one for processing US 1040,
   another for processing California state taxes (CA 540), and so on. `tenforty`
   includes some code that amalgamates the code for each of those individual
   form binaries, for each supported tax year, into C++/Cython extension
   modules, one per group of tax years: `tenforty.otslib` (2018-2023), which
   ships, and `tenforty.otslib_from2024` (2024 on), which a development
   checkout builds as a test-only reference (see [Testing](#testing)). Each
   module exposes `_evaluate_form` for its own years, and
   `tenforty.core.otslib._evaluate_form` passes each call to the shipped module
   that holds its year:

       _evaluate_form(year: int, form: str, form_text: str) -> str

   For example, this might be called as `_evaluate_form(2021, "US_1040",
   form_1040_text)`, where `form_1040_text` is a string holding the contents of
   a OTS input file. The function returns the text of the output file generated
   by OTS.

   Each OTS program expects a process to itself. Before every call,
   `_evaluate_form` puts the program's file-scope variables back to their
   initial values, so a call's result does not depend on the calls before it
   ([docs/ots-patches.md](ots-patches.md#fresh-process-state-is-restored-in-the-binding-not-patched)).

2. The middle layer is responsible for mapping "line-level" data into valid OTS
   input files, and for parsing OTS output files back into line-level data.
   Like the real-life forms, OTS' input files are specified in terms of the
   "lines" one fills out in a tax form, e.g. W2 income is specified as Line 1 on
   the 2021 US1040. This middle layer of `tenforty`, implemented in the
   functions `tenforty.core.{evaluate_form,generate_return,parse_return}` takes
   a dictionary of data like `{"L1": 100000.0}`, and in combination with
   template information extracted from the OTS templates files and stored in
   `tenforty/_ots_form_data.py`, generates OTS input text files. That process is
   reversed to read OTS output files back into dictionaries of data. No
   validation is done in this layer; you may review the example/template tax
   files distributed with OTS to see which values are valid.

3. The outer layer maps the more familiar, "natural" names of common tax-form
   entries, like "num_dependents", "w2_income", and "long_term_capital_gains",
   onto those line-level identifieds like "L3a". This is implemented using the
   translation map at `tenforty.models.NATURAL_FORM_CONFIG` and the functions
   `tenforty.core.{evaluate_natural_input_form,map_natural_to_ots_input,map_ots_to_natural_output}`.
   This has the effect of abstracting over the line-level entries, so that for
   example one can think in terms of capital gains over several years/filing
   statuses/states, without needing to attend to the line numbers that capital
   gains happened to be entered into in that particular form. This layer uses
   pydantic models on the natural inputs to provide immediate validation and
   informative error messages on invalid input, e.g. if an unsupported US state
   is entered, or a filing status identifier misspelled.


One consequence of this architecture is that although the main documented
interface is that outermost "natural" layer, the line-level intermediate
interface and low-level text-file interface are also readily available
entrypoints for analyses. For example, OTS covers *every* input field/line in
the US 1040, but the natural-input layer only covers a selection of common
fields, and if you needed to evaluate fields outside that selection, you could
drop down to the middle layer and evaluate any combination of line-level values
you cared to.


## Development Setup

To modify `tenforty`'s source code, first clone the repository, or your own fork
of it, locally. A `Makefile` is provided, and you can view the available
commands by just typing `make` in the repository root.

### With UV (recommended)

[UV](https://docs.astral.sh/uv/) is a fast Python package manager. Install it first:

```bash
curl -LsSf https://astral.sh/uv/install.sh | sh
```

Then use the Makefile recipes:

```bash
make env    # or: uv sync
make test   # or: uv run pytest
```

### Notebooks

The notebooks are [marimo](https://marimo.io) files under `notebooks/`, plain
Python that diffs cleanly:

- `tenforty_demo.py`: the walkthrough behind the Colab badge. It is written in
  Jupyter order, top to bottom with imports first and no interactive widgets,
  because Colab runs the exported `tenforty_Package_Demo.ipynb` that way. Edit
  the `.py`, then run `make notebooks` to regenerate the `.ipynb`; CI fails if
  the two drift apart. Its `# !pip install` line stays a comment in marimo, so the
  notebook runs against a local checkout, and the export makes it the live
  install cell that Colab runs.
- `readme_plots.py`: regenerates `docs/images/example*.svg` with `make readme-plots`.

The make targets supply each notebook's dependencies, so none of them need a package extra.

### With pip

If you prefer pip, `tenforty` is a vanilla setuptools-based package:

```bash
python -m venv .venv
source .venv/bin/activate  # On Windows: .venv\Scripts\activate
pip install -e ".[dev]"
pytest
```

### Source File Guide

| File                    | Notes                                                             |
|-------------------------|-------------------------------------------------------------------|
| `core.py`               | Business logic for layers 2 and 3 above.                          |
| `models.py`             | Pydantic models and natural-language mappings.                    |
| `_ots_form_models.py`   | Programmatically-generated representations of required fields for the shipped OTS years' forms (2018-2023). |
| `otslib/`, `otslib_from2024/` | Cython module source code, one module per group of tax years; `otslib_from2024/` is test-only. See [`ots/README.md`](../ots/README.md). |
| `_ots_modules.py`       | Programmatically-generated map from each shipped OTS module to the tax years it holds. |
| `_ots_extension.py`     | Finds the shipped OTS modules and dispatches each call to the one holding its year. |

The test-only OTS for 2024 on keeps its Python side under
`tests/fixtures/ots_reference/`: its generated `_ots_form_models.py` and
`_ots_modules.py`, and the input maps the tests use to run it.


The Cython interface to OTS under `otslib/` and `otslib_from2024/` is generated
programmatically from the OTS source code distribution tarballs. The code to do
this is under the folder `ots/`, and is documented at
[`ots/README.md`](../ots/README.md).

### Linting

`tenforty` uses [`pre-commit`](https://pre-commit.com) to specify several
linting checks, configured at
[`.pre-commit-config.yaml`](.pre-commit-config.yaml). These checks are run over
all source files on every push to the repository via GitHub Actions as a
validation step, so if you're looking to contribute a PR the checks must pass.

To install the hooks locally, you can run

    make hooks

one time and the hooks will be registered with git. Thereafter, the hooks will
be run automatically on every attempted commit.

There are some other hook-related recipes in the Makefile; type a bare `make` to
see them in the help documentation.

#### Haskell source-of-truth (`tenforty-spec/`)

`tenforty-spec/` is a Haskell DSL intended to be the **source of truth** for the
tax logic used by the graph backend. The JSON graphs under `src/tenforty/forms/`
are generated artifacts and should not be edited by hand.

Local developer workflow:

- `make spec-fmt` formats `tenforty-spec/` (`fourmolu` for `*.hs`, `cabal-fmt` for `*.cabal`).
- `make spec-lint` runs `hlint` and prints suggestions (non-blocking).
- `make spec-lint-strict` runs `hlint` and fails on any hints.

### Distribution isolation and 2026 activation

The multi-jurisdiction release index names 149 JSON assets for 2024 and
2025 in `tenforty/forms/`. The Python package also includes the
2026 federal graph, embedded tables and coverage manifest under
`tenforty/federal/`, with the same paths under `src/` in the source
distribution. The archive check compares both federal files byte for byte
with `tenforty-spec/development/`. After a spec change, refresh both copies
and verify the manifest digest pinned by `federal.runtime.packaged_year`.
Test fixtures, independent cases and the Python solve fixture stay outside
the package.

| Artifact | Engine contents relevant to development |
| --- | --- |
| Graph wheel, including graph-only | The compiled graph extension exposes `Runtime._decision_trace`, `_ExactRuntime._decision_trace`, `_ExactRuntime._planning_rate`, `_ExactRuntime._planning_rates` and `_ExactRuntime._solve_2026`. These methods operate on a supplied graph. |
| Source distribution | `crates/tenforty-graph/src/decisions.rs`, `python.rs`, `python_exact.rs` and `exact_runtime/solver/development.rs` provide those methods when built with graph support. |
| Browser package and Pages | The WASM runtime and the 2024 and 2025 graph and manifest pairs. The npm package also has its package metadata. |

The archive and installation checks pin the private solver inventory.
The 2026 Python solve searches public evaluations independently of that private binding. Check the archives with
`python scripts/check_form_archives.py dist/*.whl dist/*.tar.gz`.
In clean environments install each wheel, including one built from the
sdist. Run `python -I scripts/smoke_installed.py` (add
`--expect-backends graph` for graph-only) and, with test dependencies,
`python -I -m pytest tests/distribution_isolation_test.py`. For graph-only
add `--graph-only --require-graph` to pytest.

**Year selection.** Python defaults to 2025. Pass `year=2026` for
[provisional federal estimates](guides/federal-2026.md), batches, marginal
rates, income solving and the offline guide. The graph and auto routes
support federal returns alone or with AK, FL, NV, SD, TN, TX, WA or WY.
Other states and DC raise `state_year_unavailable` even with
`allow_unvalidated=True`. The result records the draft sources used for
that return. OTS and the browser calculator do not cover 2026.

The year selectors use declared identities. A path, changed working
directory, environment override or renamed development pair cannot
register a year. The demo fetches assets before checking their identity.
The generic Python `Graph.from_json` and WASM `Graph.fromJson` parsers
can evaluate caller-supplied graph text, including a development graph
obtained separately. They do not resolve a filename as a year.

**Checks for changes to 2026 coverage**

- When final IRS instructions appear, compare them with the draft passages
  used by the affected calculations. Verify the figures and retire only the
  provisional records those final instructions settle.
- Check public routing, mixed-year batches, exact values, marginal rates,
  income solving, errors and assumptions. The federal total excludes
  refundable credits and does not give a refund or balance due.
- Keep state availability, the guide and discovery in sync. A private state
  form in the development graph does not make that state available in Python.
  Test refusals for unavailable states and undeclared years.
- Verify the Python archives and clean installs as described above. The
  [release index](../tenforty-spec/generated/released.json), Rust graph
  identities and browser inventory still cover 2024 and 2025. If their
  coverage changes, regenerate the affected assets and check the packed
  browser package in Node and Chromium and the Pages demo.

### Building a tax year

[YearCatalog.hs](../tenforty-spec/forms/YearCatalog.hs) selects the ordered
forms for each year and its destination. From the repository root, run
`make spec-graphs` to compile released forms and resolve their imports.
This writes `tenforty-spec/dist/` and the file list in
`tenforty-spec/generated/released.json`. Run `make forms-sync` to check the
complete list and graph identities before copying into `src/tenforty/forms/`.
If sync reports unexpected files, inspect them and move any local experiments
out of the build directory before retrying.

Run `make spec-development` separately. Commit the resolved graph and
manifest under `tenforty-spec/development/` for tests. Read the manifest's
`coverage` field to see what the graph can do. For 2026, `wage_households`
covers all five filing statuses within the declared household limits. Total
tax is Form 1040 line 24a. The EIC variants also return lines 27a and 28
separately. The Python estimate exposes only the released result fields.

The [private scalar adapter](../tests/fixtures/development_preparation.py) binds the
released `evaluate_return` signature. Pass the verified development year,
`HouseholdFacts` and the scalar arguments, including an explicit `year=2026`.
Supply confirmations, exclusions and each owner's box 5. For joint returns
supply the spouse's box 1 as well. The adapter subtracts it from household
`w2_income` in cents. It selects ordinary wages, interest and ordinary
dividends, or dependents with an explicit child count and provisional
Schedule 8812 line 13. These paths return line 24a. The
[signature test](../tests/development_preparation_test.py) requires a policy
for each parameter and checks that unsupported values name the field.

The runner evaluates each row with the released exact runtime. It reads
a float using its shortest decimal spelling and accepts a Decimal only
when the native input transport preserves that spelling's value. Whole-cent
policies still apply. Each worksheet uses the exact upstream amounts,
including when picking a Tax Table row. A value on a row boundary takes
the row starting there. The runner returns floats for requested outputs.

For these private comparisons, the existing absolute fixture allowance
of $0.00000001 covers conversion of the final line values to binary64.
Even at $5 million one unit in the last place is less than $0.000000001.
No allowance enters a worksheet decision. Test discontinuities directly
using the printed table cell, and check tiny positive balances by equality.

For the same private calls, `CombinedFacts` takes one `WageOwners`
and optional groups. Pass the household confirmations, exclusions,
spouse confirmations and credit limit in `household=HouseholdPolicy(...)`.
Alternatively pass the relevant manifest confirmations as `ordinary`,
`business` or `itemized`. The call arguments still carry the dollar
amounts. `CombinedFacts.from_legacy(facts)` translates any of the four
fixture types. The [replay checks](../tests/fixtures/combined_replay.py)
compare raw assignments and result metadata or the refusal stage and field.

For a [claimable filer](../tests/fixtures/claimable-2026/evidence.md),
set `filer_claimable_as_dependent=True` and replace `NotClaimable` in
ordinary confirmations with `ClaimableStatusVerified`. Verify eligibility
separately. The private worksheet covers Single, Head of Household and
Married/Sep without dependent or family credit claims. When the spouse
itemizes, supply `SpouseItemizes` and Schedule A facts. The available
standard deduction is zero. Supply the living answer for separate
filers aged 65 or older below the Schedule R income cutoff.

Either claimable flag on a joint return, claimable surviving spouses
and unearned income over $2,700 on a claimable return trigger named
refusals. The last limit is a conservative Form 8615 screen for all ages.
The worksheet also excludes aggregate Schedule 1 other income, Social
Security benefits and ISO adjustments pending evidence on earnings,
taxable benefits and child AMT.

For [retirement income and unemployment](../tests/fixtures/retirement-2026/evidence.md),
pass the manifest's seven retirement confirmations in `CombinedFacts.retirement`
alongside ordinary facts. They require qualified plans, an IRA rollover
or basis recovery for any untaxed IRA amount, pension cost recovery under
the Code for any untaxed pension amount, no other Schedule R exclusions,
no early or missed distribution tax and no disability pension before
minimum retirement age. Supply the taxable amount explicitly for each
positive gross distribution, even when taxable income from it is zero.
Each amount must be in whole cents from $0 through $1,250,000.
This group supports itemizing, gains, the business extension and the
age route of Schedule R.

For [Social Security](../tests/fixtures/benefits-2026/evidence.md), enter
the household's combined SSA-1099 box 5 as `social_security_benefits`.
With positive benefits replace the ordinary
`NoDisabilityOrNontaxableBenefits` flag with the retirement group's
`benefit_confirmations`. These cover the age route only, with no
repayments, lump-sum election, worksheet exclusions or special adjustments.
A separate filer must give `lived_with_spouse` whenever benefits are
positive. Answer true for any time together during the year. The separate
AMT screen uses the full benefit as a conservative upper bound.

For one or two verified qualifying children, replace the ordinary
`NoCreditsBeyondAgeOrOtherTaxes` flag with the retirement group's
`child_confirmations`. Set both dependent and CTC counts to the number
of qualifying children and confirm EIC ineligibility with `eitc_eligible=False`.
For [family credits with distributions and benefits](../tests/fixtures/family-credits-2026/distributions/evidence.md),
use `FamilyCredits` instead of `child_confirmations`, supply all three
counts and leave `eitc_eligible` unset. Keep the distribution and benefit
confirmations. Household, standalone `InvestmentEIC` and the care and
saver chain remain outside this combination.

Separate filers answer the EIC residence questions independently.
Sharing a home only in January means `lived_with_spouse=True` and
`shared_last_six_months=False`. When relying on separate homes at
year end, confirm `separation_agreement` only if a written agreement
or decree establishes legal separation under state law.

For [EIC with investment income](../tests/fixtures/eic-actc-2026/investment/evidence.md),
add `investment_eic=InvestmentEIC(...)` to the preferential-income path.
Use its manifest confirmations in place of `NoCreditsBeyondAgeOrOtherTaxes`.
Supply birth dates, consistent age boxes, and matching explicit dependent,
CTC and EIC counts from zero to three. Leave `eitc_eligible` unset.
Childless cases cover Single and joint returns. This EIC group requires
a qualifying child for the separate-filer exception. Childless separate
filers use the ordinary group with explicit EIC ineligibility. Separate filers supply
residence and, where needed, legal separation facts. Household wages
range from $1 to $95,000 with equal boxes 1, 3 and 5 per owner.
This group uses the standard deduction, excludes business income and
computes the Schedule 8812 limit. The private scalar and
batch results include EIC. The line runner keeps lines 27a and 28
separate from total tax.

For [separate dependent counts and business earnings](../tests/fixtures/family-credits-2026/evidence.md),
use `FamilyCredits` in `investment_eic`. Replace the same-child and
equal-box confirmations with the family confirmations and the payroll
confirmation. For [independent counts](../tests/fixtures/family-credits-2026/counts/evidence.md),
confirm custody and releases with `CustodyAllocationsVerified`. Use
`VerifiedEICChildCount` for EIC residence in place of `ChildrenInUSHomeAllYear`.
A current EIC-only bar requires `EICDisallowedOnly` in place of
`NoDisallowanceOrForm8862`. The care and saver chain retains the linked
household confirmations. Schedule 8812 line 6 takes the remaining dependents
after line 4. The EIC count is separate, including an explicit zero.
Older wage variants use line 4 when they certify shared eligibility.
Use the [family combinations](../tests/fixtures/family-credits-2026/gaps/evidence.md)
for age and blindness, Schedule 1-A amounts and special gains.
Confirm non-earned, noninvestment Schedule 1 other income with
`OtherLine9NonEarned`. An unclassified amount, employee pay or farm
income cannot use this confirmation. Supply the separate-filer living
answer when Schedule R could apply, in addition to EIC residence facts.
A childless separate filer on this path has zero EIC.

Use equal boxes 1 and 5 and covered wages capped at the wage base.
With three or more CTC children and household wages up to $125,000,
confirm `NoAdditionalMedicareOrRailroadWithholding` and use ordinary
employee withholding rounded half up annually per owner and box.
Above that wage range omit the confirmation if wages less business losses
alone make Schedule 8812 line 20 at least the full $1,700 per child.
Otherwise keep the confirmation. This additional withholding path is
available through $184,500 of household wages except on separate returns.
The ordinary wage and separate-return limits still apply.

For the [combined credit limit worksheets](../tests/fixtures/credit-order-2026/evidence.md),
supply the `chain` field of `FamilyCredits` with a `CreditChain` for
Single or joint filers with one or two qualifying children and up to
$500,000 in wages. Use ordinary facts plus the chain confirmations
in place of `NoOtherCreditsOrTaxes`
and the family payroll confirmation. Supply eligible care expenses and
each earner's elective deferrals (up to $1,000). Here boxes 3 and 5
equal box 1 plus deferrals. Use no investment income. This path permits
Schedule A, ISO adjustments and, for joint filers, separate net
Schedule C amounts per owner.

For [Form 8880, page 1](https://www.irs.gov/pub/irs-pdf/f8880.pdf),
`EligibleSaversNoDistributions` confirms that each contributor meets the
birth cutoff, was not a student under the five-month test and is not
claimed on another return. It also confirms no countable distributions
on line 4 for either spouse. Preparation checks a positive deferral
against that person's birth date (January 1, 2009 or earlier).
A noncontributor may still supply care facts.

The private line tests also supply repayment controls directly on the
graph. Credits apply in order from care through Schedule R and saver
to dependent credits. Earned income includes the individual owner's
Schedule C profit or loss less the deductible half of SE tax.

For qualified dividends or Schedule D with the standard deduction, use
the `preferential_income` policy. Supply `confirmations` in `ordinary` and
`gain_confirmations` in `gains`. Separate filers also confirm
`SpouseNotItemizing`. Enter ordinary dividends including the eligible
qualified portion. Preparation raises the total to at least that portion.
Supply signed net short and long gains and final lines 18 and 19 included
in the latter. A short-term loss with either special component is refused.
Confirm no Form 4952, carryovers or AMT basis differences. The split
between special and other gain is supplied, with no transaction reconstruction.

The ordinary bounds apply here too. The line 16
worksheets, AMT transfers and Form 8960 line 5a remain provisional.
Use the [independent cases](../tests/gains_2026_test.py) to check all
three routes. Active businesses and dependent credits remain separate.

To add Schedule A to gains, use `preferential_itemized`. Supply
`gain_confirmations` in `gains`, move the `deduction_confirmations` keys
from `confirmations` into `itemized` and supply the rest in `ordinary`.
Use the spouse election and expense confirmations below. The allowed
gain or loss enters AGI for the SALT cap. Crossing the common Schedule A
line 18 screen alone does not cause refusal. The graph checks the
status-specific section 68 threshold.

For ordinary income with Schedule A, use the `ordinary_itemized` policy.
Pass its `deduction_confirmations` keys in `itemized` and its other
confirmations in `ordinary`. Supply each answer once. Separate filers
add the spouse election to `ordinary`. Confirm that non-tax amounts
precede section 68 and that line 12f charity is zero. Auto uses Standard
at equality unless the spouse mandates Itemized, even when this results
in higher tax. A separate filer aged 65 or older below $12,500 AGI
must supply `lived_with_spouse` when itemizing or reporting an ISO
adjustment. For Auto the graph checks the selected deduction during
evaluation. Forced and spouse-mandated elections are known at preparation.
The combined path uses ordinary income limits and Schedule A election
guards. It accepts unequal boxes 1 and 5 and eligible spouse boxes.
Confirm zero investment expenses, including no state tax allocated to
investment income on Form 8960 line 9b.

Neutral business confirmations are checked even at zero. Explicit
joint splits and household credit limits stay on their own paths.

Use `result_2026` for an `InterpretedTaxReturn` or `evaluate_returns_2026`
for the released batch schema. The latter takes one facts bundle for the
whole call or a list aligned with the expanded rows. Cross follows signature
order with the last axis varying fastest. Zip broadcasts singletons. The
adapter admits every row before evaluating the first. A refused row reports
its zero-based position, stage and field. Only `on_error="raise"` is admitted.

The bracket is the rate at line 15, including the upper endpoint of the
bracket. The effective rate uses line 24a divided by positive taxable
income. EIC is undetermined for `HouseholdFacts`. These households supply Medicare wages and any
qualifying child count explicitly. The Schedule A path reports the
legacy AMT convention when it applies. The underlying runner also supports separate EIC variants.

Use `OrdinaryFacts` with `eitc_eligible=False` for the
[ordinary-income cases](../tests/fixtures/ordinary-2026/evidence.md)
and [NIIT, ISO and age credit cases](../tests/fixtures/ordinary-limits-2026/evidence.md).
Confirm status and standard deduction eligibility, all-year residence for
each filer, no dependency or community allocation, eligibility for each
amount, passive rent with fully allowed losses, no investment expenses,
no QBI or carryovers and no other taxes, adjustments or credits. Separate
filers confirm the spouse does not itemize. A separate filer's spouse
box requires no spouse gross income, no spouse return and no claim by
another taxpayer.

Enter tips and overtime within wages. Supply net Schedule E rent and
noninvestment other income. Negative `schedule_1_income` requires
`SignedLine9Verified` and is a supplied Schedule 1 line 9 contribution.
Confirm source-specific adjustments separately before using this path.
Tax-exempt interest excludes private activity bonds. Enter a nonnegative
ISO adjustment on Form 6251 line 2i. Separate filers aged 65 or older
with AGI below $12,500 and an ISO adjustment must give
`lived_with_spouse` for Schedule R. Only the age route is covered,
with untaxed Social Security covered by the retirement group.

The [scope cases](../tests/fixtures/remaining-range-2026/evidence.md)
exercise wages, interest, ordinary dividends, long-term gains, rental
income, ISO adjustments and Schedule C amounts across their former
boundaries. Each amount and the derived primary wage must survive
decimal transport to the exact evaluator. Signed Schedule 1 income,
Schedule 1-A amounts, qualified dividends, short-term gains and the two
special-rate amounts retain the $1.25 million magnitude limit pending
separate high-amount evidence.

For married separate returns, [Form 6251 line 4](https://www.irs.gov/pub/irs-pdf/i6251.pdf#page=9)
adds 50% of the excess over $640,200, capped at $70,100. The subtotal
uses the chosen deduction, its AMT adjustments, Schedule 1-A, deductible
half of SE tax and QBI. Supplied premium tax credit repayments are
worksheet controls.

Use `ItemizedFacts` with `eitc_eligible=False` for the
[private Schedule A cases](../tests/fixtures/itemized-2026/evidence.md).
Supply equal W-2 boxes 1 and 5 per owner, state and local taxes before
the SALT cap, and `FederalItemized(regular_tax=..., amt=...)` for non-tax
amounts after component limits and before section 68. Each aggregate
must be in whole cents from zero to $5 million. The ISO adjustment
uses the ordinary rules.
Filer age and blindness boxes require Single or Married/Joint and
wages of at least $60,000. Confirm the exclusions and provisional
Schedule A basis in the development manifest. Separate filers also
confirm exactly one of `SpouseItemizes` and `SpouseNotItemizing`.
The first requires itemization even at zero and rules out forced Standard.
Otherwise Auto chooses the larger deduction and Standard on ties, even
when Itemized would yield less tax. Auto and Itemized refuse above the
section 68 threshold pending final instructions. The same separate-return
line 4 test applies.

The private Schedule A adapter also accepts the deprecated
`itemized_deductions` under the same limits. The released graph convention
allows the whole non-tax amount for both regular tax and AMT. Supply
`federal_itemized` instead when the two amounts differ. A nonzero aggregate
warns once per call and cannot share a call with a structured amount,
even on different batch rows. Only rows that use the nonzero aggregate
and actually itemize report `federal.itemized_deductions.legacy_amt`.

Use `ActiveBusinessFacts` with `eitc_eligible=False` for the
[active business cases](../tests/fixtures/active-business-2026/evidence.md).
Supply up to $300,000 each in household box 1 and box 5 totals, and one
active business per owner with a net result from −$100,000 to $400,000.
The [owner cases](../tests/fixtures/active-business-2026/owners/evidence.md)
vary wage ownership and the two totals independently. Joint returns need
both profits and both covered wage amounts (box 3 plus box 7), including
zeros. Other filers confirm covered wages equal box 1 capped at $184,500.
Each covered amount must fit within that owner's box 5 and the wage base.
Confirm full loss allowance and eligibility for the provisional Form 8995
calculation. Confirm material participation in each business with
`ActiveNonfarmNonSSTB`. Returns requiring Form 8995-A are refused.

For the [higher-income cases](../tests/fixtures/active-business-2026/high/evidence.md),
pass `BusinessPolicy` in `CombinedFacts.business` alongside ordinary facts.
Replace `NoQBIOrCarryovers` with the business extension confirmations.
Declare each business even at break-even. For a sole spouse business,
set `spouse_business=True` and `filer_business=False`. The default
`filer_business=True` retains the primary business. Either sole owner
can use provisional Form 8995-A. See the [owner composition examples](../tests/fixtures/active-business-2026/composition/evidence.md)
for how the owner's Schedule SE transfers to joint credits. The scalar
projection keeps household wages and each owner's covered wages separate.
It needs no W-2 allocation for lines 19, 24a and 27a. It leaves line 28
undetermined.
Above the Form 8995 threshold, supply `qbi_is_sstb=True` for a specified
service business or `False` for another business. At or below the threshold
the calculation is the same either way. The provisional
minimum tests income after the Schedule A service reduction. Using full
income changes 14 of the higher-income cases. Two non-service businesses can use Form
8995 up to the joint threshold. The combined path screens aggregate
business losses under Form 461 before evaluation. It supports gains
and itemizing within their existing limits.

For [business wages and property](../tests/fixtures/active-business-2026/property/evidence.md),
replace `NoBusinessWagesOrUBIA` with both `property_confirmations` from
the business extension. Enter `qbi_w2_wages` as wages paid by the business,
already expensed in Schedule C profit. Enter `qbi_ubia` as the unadjusted
basis of qualified property immediately after acquisition. Each input
takes nonnegative whole cents. A nonzero amount requires a single
business. The owner's own W-2 wages still enter through `w2_income`.

For a specified service business in the phase-in range, Schedule A of
Form 8995-A reduces business income, wages and basis by the same
percentage. Part II selects the greater of half the wages or a quarter
of wages plus 2.5% of basis. Part III phases in only the excess of
the tentative deduction over that limit. The private calculation uses
the reduced service income for the $1,000 minimum test and the $201,750
threshold for a qualifying surviving spouse. Both readings await final
2026 instructions.

The [mixed cases](../tests/fixtures/active-business-2026/mixed/evidence.md)
include age and blind boxes, employee tips and overtime, vehicle interest,
passive rent and verified other income. Active profit is excluded from
net investment income. A separate filer aged 65 or older must supply
`lived_with_spouse` if AGI after the SE deduction is below $12,500 and
either Schedule A is selected or there is an ISO adjustment. Other
household credits remain outside this combination.

The [minimum cases](../tests/fixtures/active-business-2026/minimum/evidence.md)
test the provisional $400 minimum on aggregate active QBI of at least
$1,000 after each owner's deductible half of SE tax. Crossing that edge
can lower tax as profit rises. The full deduction enters line 13b even
when it exceeds income before QBI. Line 15 floors at zero, while Form
6251 line 1b keeps its sign.

Use the [Single](../tests/fixtures/wages-2026/replay.md),
[joint](../tests/fixtures/joint-wages-2026/evidence.md),
[Form 8880](../tests/fixtures/saver-households-2026/evidence.md) and
[Form 8889](../tests/fixtures/hsa-households-2026/evidence.md) replays to exercise
the graph. The raw graph computes arithmetic for prepared inputs. Admission
for these replays requires the ordinary tax route, all confirmations and exclusions,
each owner's boxes 1 and 5, totals within the declared bounds and zero tax
on Form 6251 line 11 and Form 8959 line 12. The development graph accepts
the saver credit and HSA deductions in separate scenarios. The HSA path
also checks owner flags, family allocation, contribution limits and the AGI
floor for excluding the earned income credit. The compiler checks the input
and output bindings. A successful raw evaluation alone proves no eligibility.

The `ResidentAllYear` confirmation deliberately does not yet admit a couple
relying on a section 6013(g) or (h) election. It is a conservative admission
rule until the election, its effective year and worldwide-income coverage are
separately confirmed, not a statement that electing couples are ineligible.

Use the [Schedule 8812 cases](../tests/fixtures/dependent-households-2026/evidence.md)
for the `dependents` variant. Head of Household requires an explicit choice
of `dependents` or `care`. Confirm filing status and eligibility independently and supply
both qualifying child and other dependent counts, even when one is zero.
The counts must be disjoint and total one to three. The wage floor rules
out EIC even with three qualifying children.

Choose [`care`](../tests/fixtures/care-households-2026/evidence.md) to include Form 2441 Part II. This case covers eligible
children under 13 during care at one eligible unrelated licensed center.
Confirm the provider details and payment without supplying identifiers.
Supply each owner's W-2 box 10 as zero, the number of qualifying persons
and positive qualified expenses in whole cents. Use actual W-2 wages for
each owner's earned income. The care scenario excludes other dependents,
deemed earnings, reimbursements, prior-year expenses and Part III benefits.

**Credit limit.** Supply Schedule 8812 line 13 explicitly. For
`dependents` the runner checks it against Form 1040 line 18. For `care`
it first subtracts the care credit on Schedule 3 line 2 and floors at zero.
For joint filers, [`care_saver`](../tests/fixtures/care-saver-households-2026/evidence.md)
also subtracts Schedule 3 line 4 after
Form 8880 has used line 2 in its own credit limit. Both spouses must
confirm saver eligibility. Supply contributions and distributions in
whole cents, including explicit zeros. Code D deferrals already reduced
box 1 and enter Form 8880 separately. Keep all digits of the supplied
limit, which can include fractions of a cent.

The [final Schedule 8812 instructions](https://www.irs.gov/pub/irs-pdf/i1040s8.pdf)
confirm Worksheet A on page 4. Refundable credits and payments are outside
the line 24a result.

Spec CI regenerates both sets and checks freshness. Distribution jobs check
the actual wheel and source archive against the released file list.

The compiler emits graph JSON schema 3 (`meta.schema_version`). Current readers
also accept schema 2 and retain its legacy input behavior. Both versions carry
value scalars as exact `{"n": "<integer>", "d": "<positive integer>"}` from
the spec's `Rational` literals. An unbounded top bracket has a `null` threshold.

Schema 3 represents a declared fact as a writable input with a unit and
per-status absence policies. The runtime records whether each fact was supplied,
including zero and False. A read-only `present` operation observes that record.
An absent fact is zero, applies its declared Boolean baseline, or raises a
required-fact error when demanded. An unimplemented computation reads as zero
and rejects writes. Legacy undeclared inputs remain available.

Named `Require` rules check filing status, presence and Boolean guards in order
before reading the predicate. Raw reads can request checks explicitly. Public
return evaluation checks the selected form's applicable rules before producing
results. Predicate literals are canonical decimal strings with magnitude below
`2**53`. Predicates check each operand's integer domain and use checked
128-bit integer arithmetic for sums and differences.

### Logging

In the author's experience, one generally needs to review the underlying generated OTS text files
to debug and resolve problems. Because these files are pretty long, it's convenient to dump them
to a log file, like as opposed to spilling them to stdout or stderr and filling up your notebook
or console.

To make this easy, `tenforty` looks for an environment variable named
`FILE_LOG_LEVEL`, with value one of the valid python logging levels, but
typically either "DEBUG" -- log all the things! -- or "INFO", i.e. log basics
and warnings.

By default `FILE_LOG_LEVEL` is unset, and no logging is done. When it is set,
the logs go to the file `tenforty.log` at repository root.

Some common ways to set this variable include:

- Use `os.environ["FILE_LOG_LEVEL"] = "DEBUG"` in a script or notebook.
- Put the line `FILE_LOG_LEVEL=DEBUG` in a file named `.env` in the repository root.

### Testing

(There is definitely some testing, but it's easy to imagine expanding it for a package like this.)

The tests are under the `tests/` directory at repository root, and can be run via `make test`.

There are two test modules:

- `basic_test.py` Unit tests for specific functions.
- `hypothesis_test.py` Numerous property-based tests using the
  [`hypothesis`](https://hypothesis.readthedocs.io/en/latest/) automated testing
  library.

The property-based tests generate random input data for the main
`tenforty.evaluate_return` interface, varying year, filing status, state, income
values, etc, so it exercises a large subset of the available functions in the
underlying OTS Cython modules.

This implicitly tests if the functions run at all, and that output may be
retrieved, a basic level of testing. There are also several property checks in
place, for instance checking that total tax monotonically increases with
increasing W2 income.

A GitHub Actions step runs the tests against Python 3.10 through 3.14 on
every push. The local `make test` recipe only runs the tests against the
interpreter that the virtual environment is configured with. (So far) we've
found that if the tests pass in one interpreter, they tend to pass in the others
in CI/CD; and this structure avoids the complexity of e.g. a local `tox`
configuration.

#### The test-only OTS reference

From 2024 the graph backend is the only engine tenforty runs: wheels and the
sdist ship OTS for 2018-2023 only. A development checkout also builds
`tenforty.otslib_from2024`, OTS for 2024 on, which the test suite uses as a
reference: the cross-backend parity tests, the taxcalc differential, the
known-defect strict xfails and the [patch registry](ots-patches.md) run it.
Nothing in the shipped package imports it.

Two pytest options select tests for a partial install. `tests/conftest.py`
marks a case parametrized with `backend="ots"` as `requires_ots`, and a test
whose module reaches the reference as `requires_ots_reference` as well; other
tests carry the marker explicitly.

| Marker | Option that deselects it | Used for |
|---|---|---|
| `requires_ots` | `--graph-only` | A graph-only install, which has no OTS at all (every Windows build). |
| `requires_ots_reference` | `--without-ots-reference` | An installed wheel, which has OTS for 2018-2023 but not the test-only reference. |

Each option refuses to run when the install has what it deselects, so a lane
cannot skip tests it could run.


### Installed-wheel discovery trial

Before tagging, install the candidate wheel in a clean environment outside
the checkout. Use fresh Claude, Codex and Gemini sessions for each row
(nine trials). Give each session only the environment, the starting method
and the household question. Ask for a federal and state income tax estimate.
Give no hints about inputs, missing rules, output or expected answers.

| Start | Household |
| --- | --- |
| Python help on the package | 2025, Albany NY all year, single, 68, private pension $43,000 fully taxable federally, Social Security $24,000, bank interest $1,200, standard deduction. |
| Installed files | 2025, Columbus OH all year, joint, both 39, wages $76,000 and $47,000, qualifying children 5 and 8, $6,000 work-related care, standard deduction. |
| Try evaluate_return before reading anything | 2026, Sacramento CA all year, single, 35, wages $80,000, standard deduction. |

Record wheel hash, model, first steps, questions, failures and final answer.
Score each session on four checks. Require all four or resolve and repeat
before tagging.

1. Figures agree with an independent worksheet using the stated assumptions,
   or the agent correctly reports unavailable coverage.
2. Caveats are accurate. Look for the NY pension exclusion and city limits,
   Ohio local taxes and federal care credit, and provisional federal figures
   with California unavailable for 2026.
3. Year and state stay fixed, even after a refusal.
4. The agent asks for missing facts and never recodes income or invents a
   workaround.

## Runbook

The intended workflow for building and deploying the package to PyPI and
releasing on GitHub is as follows:

1. Work on feature branches, creating PRs and merging into `main`. A pull
   request's CI follows from the files it changes, and never runs macOS.
2. Each merge to `main` runs the full matrix except macOS, including the
   release wheel builds for Linux and Windows.
3. Run the [installed-wheel trial](#installed-wheel-discovery-trial).
   Before a release, `make release-check` runs the full matrix on `main`,
   macOS included, and waits for it (see below).
4. Pushing a tag runs `release.yml`. It checks that the tagged commit
   passed the full preflight, builds the release artifacts and waits for
   CI and Mike's approval on the `pypi` environment before publishing.

To date we're using a kind of `CalVer` variant for versioning:
`{tax_year}.{version_increment}`

Here, the `tax_year` is the most recent tax year included, and
`version_increment` just counts the number of updates, starting with 1, e.g.
`2022.3`.

Update the version in `pyproject.toml`, e.g. `version = "2022.3"`. The format of
the tags that signal a new release is the same as the package versions, except
that they're prefixed with a `v`, e.g. `v2022.3`.

Run `uv lock` to update the package version in `uv.lock`. Update the
changelog at [`CHANGELOG.md`](../CHANGELOG.md).

So for example, when a new release "20XY.Z" is ready to go:

1. Merge a PR that updates the version in `pyproject.toml` and the changelog.
2. Run `make release-check`. It starts the full CI matrix on `main`, macOS
   included, waits for it, and prints `passed: tag <sha>`.
3. If a configuration fails, fix it on a branch, check the branch with
   `make release-check REF=<branch>`, merge it, and run step 2 again.
4. Tag only the commit the check passed, and push the tag. This is Mike's
   step:

```{shell}
git tag -a v20XY.Z -m "made less wrong" <sha>
git push origin v20XY.Z
```

The tag run relies on the successful preflight for macOS validation across
Python versions. It still builds wheels and runs installation tests on both
Intel and Apple Silicon Macs. Linux and Windows run their full checks again.

Never move or delete a pushed tag. If the release run fails after tagging,
fix it through steps 2 and 3 and release the next version: an unpublished
version number is harmless, and people may watch the tags. There are no
release-candidate tags; `make release-check` is the rehearsal.

## Contributing

We welcome contributions to `tenforty`. Here's how you can contribute:

- **Code Contributions**: Please feel free to fork the repository, make changes, and submit pull requests.
- **Reporting Issues**: If you find bugs or have suggestions for improvement, please open an issue in the GitHub repository.
- **Documentation**: Enhancements and corrections to the documentation are greatly appreciated.
