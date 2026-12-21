# tenforty

[![GitHub Actions](https://github.com/mmacpherson/tenforty/actions/workflows/ci.yml/badge.svg)](https://github.com/mmacpherson/tenforty/actions/workflows/ci.yml)
[![PyPI](https://img.shields.io/pypi/v/tenforty.svg)](https://pypi.org/project/tenforty/)
[![Python Version](https://img.shields.io/pypi/pyversions/tenforty.svg)](https://pypi.org/project/tenforty/)
[![License](https://img.shields.io/github/license/mmacpherson/tenforty.svg)](https://github.com/mmacpherson/tenforty/blob/main/LICENSE.txt)

**Understand your taxes before you file.** Preview your US federal and
state income taxes with `tenforty`. When TurboTax or your accountant
prepares your return, compare the two and ask about the differences.

`tenforty` does the arithmetic. An AI assistant can help you understand
what drives the result. Start with “Why is my taxable income lower than
my pay?” Then try “What if I sold another $50,000 of stock?”

## Choose how to start

- **[Use a desktop assistant][desktop]** to set up tenforty and run your first comparison. You can stay in the app.
- **[Run it yourself](#install)** with a terminal and Python. Keep the script to rerun when a new tax form arrives.
- **[Try the browser calculator][calculator]** with a [sample return][sample]. No installation. For dependents or age-based benefits, check the Python library’s coverage.

**[Where do my figures go?][privacy]** The calculation can run on your
computer. A hosted assistant can still receive prompts, files and results.
Start with fictional amounts, then choose a setup that fits your needs.

- [Work offline][offline] with a model on your computer.
- [Use a zero-retention host][zdr] that processes your prompts under its retention policy.
- [Use your usual assistant][chat] after checking your account’s privacy settings.

To try Python in a hosted notebook, open the sample in Colab.
[![Try In Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/mmacpherson/tenforty/blob/main/notebooks/tenforty_Package_Demo.ipynb)

`tenforty` is for information and education. It does not give tax advice, and
its results are estimates, not a filing.


## Install

```sh
pip install tenforty
```

Python 3.10–3.15 on Linux, macOS and Windows. [Installation][installation]
covers Windows, which computes 2024 and 2025 only, and building from source.


## Your first return

`evaluate_return` computes one return. Here is a married couple in California
with two children and $100,000 of wages, for the 2025 tax year:

``` python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="CA",
    filing_status="Married/Joint",
    num_dependents=2,
    w2_income=100_000,
)
result.federal_total_tax, result.state_total_tax, result.total_tax
```

<!-- readme-output: value -->
``` python
(3346.0, 1130.0, 4476.0)
```

`filing_status` is one of `"Single"`, `"Married/Joint"`, `"Married/Sep"`,
`"Head_of_House"` or `"Widow(er)"`; it defaults to `"Single"`, and `year`
defaults to 2025. Other income goes in its own input, such as
`taxable_interest`, `ordinary_dividends`, `long_term_capital_gains` or
`self_employment_income`. The result also has adjusted gross income, taxable
income, tax brackets and effective rates for both returns, plus the federal
credits; `result.model_dump()` shows them all. The [API reference][api] lists
every input and result field.

### What tenforty assumed

Some things that change your tax can't be read from these inputs, such as
whether you rent your home. When `tenforty` has to assume something, it says so
in `result.assumptions`:

``` python
[assumption.id for assumption in result.assumptions]
```

<!-- readme-output: value -->
``` python
['ca.form_540.line_46.renters_credit_not_claimed', 'ca.schedule_ca.line_1.federal_wages']
```

Each assumption's `text` explains the choice in plain words and says which
input replaces it. Here, California's renter's credit was not claimed, and
California wages were taken to equal federal wages. The [California page][ca]
explains both.


## What is covered

- **Tax years:** federal returns for 2018–2025.
- **States, 2024–2025 (full-year residents):** [Arizona][az], [California][ca], [Illinois][il],
  [Indiana][in], [Maine][me], [Massachusetts][ma], [Michigan][mi],
  [Mississippi][ms], [New Jersey][nj], [New York][ny], [North Carolina][nc],
  [Ohio][oh], [Oregon][or], [Pennsylvania][pa] and [Virginia][va]. Each state's
  page says what its results mean and what it needs from you.
- **No state income tax:** AK, FL, NV, SD, TN, TX, WA and WY, in every year.
- **States before 2024:** fewer, varying by year;
  [Backends][states-before-2024] lists them.
- **Other states:** still in progress, so not computed unless you ask; see
  [Backends][backends].


## Compare many scenarios at once

`evaluate_returns` takes a list for any input and computes every combination,
returning a [polars][polars] dataframe (call `.to_pandas()` for pandas). Here
is a small tax table over wages:

``` python
from tenforty import evaluate_returns

evaluate_returns(
    w2_income=list(range(50_000, 250_001, 50_000)),
    state="CA",
    filing_status="Married/Joint",
    num_dependents=2,
)[
    [
        "w2_income",
        "federal_effective_tax_rate",
        "federal_tax_bracket",
        "state_effective_tax_rate",
        "state_tax_bracket",
    ]
]
```

The rates are percentages, shown here to two decimals. The effective rates
divide tax by taxable income:

<!-- readme-output: table -->
| w2_income | federal_effective_tax_rate | federal_tax_bracket | state_effective_tax_rate | state_tax_bracket |
|----------:|---------------------------:|--------------------:|-------------------------:|------------------:|
|     50000 |                       0.00 |                  10 |                     0.00 |                 2 |
|    100000 |                       4.88 |                  12 |                     1.28 |                 6 |
|    150000 |                       9.70 |                  22 |                     3.32 |                 8 |
|    200000 |                      13.35 |                  22 |                     4.86 |               9.3 |
|    250000 |                      15.44 |                  24 |                     5.79 |               9.3 |

Pass `mode="zip"` to pair the lists element by element instead of crossing
them. [Examples][examples] plots tax against income, year, capital gains and
stock options.


## What is my marginal rate?

`marginal_rate` gives your marginal tax rate on an input, as a fraction, for
planning. A single filer in California earning $120,000 pays about 33 cents of
federal and state tax per extra dollar of wages:

``` python
from tenforty import marginal_rate

marginal_rate(year=2025, state="CA", w2_income=120_000)
```

<!-- readme-output: value -->
``` python
0.333
```

Tax tables and rounding to whole dollars mean the actual change from one extra
dollar can differ; [the API reference][api-marginal-rates] explains. Pass
`wrt="long_term_capital_gains"` (or any other dollar input) for a different
input, or use `marginal_rates` to get every input at once.
[More marginal-rate planning examples][planning-examples] work through larger
cases.


## How much income gives a given tax?

`solve_for_income` works backwards from a tax amount. The wages at which a
single filer owes $20,000 of federal tax in 2025:

``` python
from tenforty import solve_for_income

solve_for_income(20_000, year=2025, filing_status="Single")
```

<!-- readme-output: value -->
``` python
128887.5
```

`for_input=` solves for another input, such as `"long_term_capital_gains"`, and
`output=` targets another result, such as `"state_total_tax"`.
`marginal_rate` and `solve_for_income` work for the 2024 and 2025 tax years.

Tax often moves in small steps, so a round target can fall between two of
them: `solve_for_income` then raises an error that says where, and
`on_step="closer"` returns the nearer side and how far it misses
([details][solver-steps]).


## Choosing the calculation engine

For 2024 and 2025 returns, `tenforty` uses its own engine wherever it supports
the return. It covers more states, such as Illinois, reads the state facts
below, and is the engine behind `marginal_rate` and `solve_for_income`:

``` python
from tenforty import evaluate_return

evaluate_return(year=2025, state="IL", w2_income=100_000).state_total_tax
```

<!-- readme-output: value -->
``` python
4809.0
```

Returns it does not support, including every year before 2024, go to
[Open Tax Solver][ots], a long-running open-source tax program, where that
program covers them. Pass `backend="ots"` to compute a return on Open Tax
Solver instead.

[Backends][backends] says which engine computes each return and how the two
differ.


## Facts only some states need

A few state rules turn on a fact the general inputs can't show. Ohio's joint
filing credit, for example, depends on whether each spouse has at least $500 of
qualifying income of their own. You pass such facts with `state_facts`:

``` python
from tenforty import evaluate_return
from tenforty.state_facts import OH

evaluate_return(
    year=2025,
    state="OH",
    filing_status="Married/Joint",
    w2_income=90_000,
    state_facts=OH(spouses_both_have_qualifying_income=True),
).state_total_tax
```

<!-- readme-output: value -->
``` python
1896.0
```

Indiana returns, joint returns in Ohio, Virginia and Mississippi, separate
returns in North Carolina, and a qualifying surviving spouse's return in
Mississippi each need such a fact. Without it, `tenforty` raises an error
naming the exact fact to pass, instead of guessing; [State facts][state-facts]
lists them all.


## Itemized deductions

Pass your state and local taxes as `state_and_local_taxes`; `tenforty` applies
the federal cap. Pass your other itemized deductions, after their federal
limits, as a `FederalItemized`. It takes two amounts: what the regular tax
allows and what the alternative minimum tax allows, which are the same unless
one of your deductions is refigured for the AMT.

``` python
from tenforty import FederalItemized, evaluate_return

result = evaluate_return(
    year=2025,
    filing_status="Single",
    w2_income=150_000,
    state_and_local_taxes=8_000,
    federal_itemized=FederalItemized(regular_tax=25_000, amt=25_000),
)
result.federal_taxable_income
```

<!-- readme-output: value -->
``` python
117000.0
```

`tenforty` itemizes when that beats the standard deduction; pass
`standard_or_itemized="Standard"` or `"Itemized"` to choose.
[Itemized deductions][itemized-deductions] explains both amounts and how states
treat them.


## Limitations

- The Net Investment Income Tax and Additional Medicare Tax are computed for
  2024 and 2025 only. Earlier years report them as zero, which understates the
  total tax if they apply to you.
- How thoroughly results are checked varies by state and income type. The
  [evidence summary][evidence-summary] says what is checked against independent
  published values for each kind of return.


## More documentation

- [API reference][api]: every input, result field and batch column.
- [Backends][backends]: which engine computes which return.
- [Error handling][error-handling]: exceptions and the `on_error` policies.
- [Migrating to the graph default][migrating]: what changes from releases
  that computed on Open Tax Solver by default.
- [Related projects][related-projects]: Tax-Calculator, TAXSIM and
  PolicyEngine, built for policy research, and how `tenforty` differs.
- [A blog post][blog] on the ideas behind `tenforty`.


## Contributing

Contributions are welcome. See the [Contributing Guidelines][contributing], the
[Development Guide][develop] and the [IRS validation][irs-validation] record of
how tests use official sources.


## License and acknowledgments

`tenforty` is released under the MIT License. It relies on the
[Open Tax Solver][ots] project for much of its tax computation.

[installation]: https://github.com/mmacpherson/tenforty/blob/main/docs/installation.md
[api]: https://github.com/mmacpherson/tenforty/blob/main/docs/api-reference.md
[ca]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/CA.md
[az]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/AZ.md
[il]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/IL.md
[in]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/IN.md
[me]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/ME.md
[ma]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/MA.md
[mi]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/MI.md
[ms]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/MS.md
[nj]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/NJ.md
[ny]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/NY.md
[nc]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/NC.md
[oh]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/OH.md
[or]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/OR.md
[pa]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/PA.md
[va]: https://github.com/mmacpherson/tenforty/blob/main/docs/states/VA.md
[states-before-2024]: https://github.com/mmacpherson/tenforty/blob/main/docs/backends.md#states-before-2024
[backends]: https://github.com/mmacpherson/tenforty/blob/main/docs/backends.md
[polars]: https://pola.rs
[examples]: https://github.com/mmacpherson/tenforty/blob/main/docs/examples.md
[api-marginal-rates]: https://github.com/mmacpherson/tenforty/blob/main/docs/api-reference.md#marginal-rates-for-every-input
[planning-examples]: https://github.com/mmacpherson/tenforty/blob/main/docs/autodiff-applications.md
[ots]: https://opentaxsolver.sourceforge.net/
[state-facts]: https://github.com/mmacpherson/tenforty/blob/main/docs/state-facts.md
[itemized-deductions]: https://github.com/mmacpherson/tenforty/blob/main/docs/itemized-deductions.md
[evidence-summary]: https://github.com/mmacpherson/tenforty/blob/main/docs/evidence-summary.md
[calculator]: https://mmacpherson.github.io/tenforty/#calculator
[sample]: https://github.com/mmacpherson/tenforty/blob/main/docs/coding-agent.md#try-a-sample-return
[offline]: https://github.com/mmacpherson/tenforty/blob/main/docs/coding-agent.md#work-offline
[zdr]: https://github.com/mmacpherson/tenforty/blob/main/docs/coding-agent.md#use-a-zero-retention-host
[chat]: https://github.com/mmacpherson/tenforty/blob/main/docs/coding-agent.md#use-claude-chatgpt-or-gemini
[desktop]: https://github.com/mmacpherson/tenforty/blob/main/docs/coding-agent.md#use-a-desktop-app
[privacy]: https://github.com/mmacpherson/tenforty/blob/main/docs/coding-agent.md#choose-where-your-figures-go
[error-handling]: https://github.com/mmacpherson/tenforty/blob/main/docs/error-handling.md
[migrating]: https://github.com/mmacpherson/tenforty/blob/main/docs/migrating-to-graph-default.md
[related-projects]: https://github.com/mmacpherson/tenforty/blob/main/docs/related-projects.md
[blog]: https://finedataproducts.com/posts/2024-03-10-tax-scenarios-with-ai/
[contributing]: https://github.com/mmacpherson/tenforty/blob/main/CONTRIBUTING.md
[develop]: https://github.com/mmacpherson/tenforty/blob/main/docs/develop.md
[irs-validation]: https://github.com/mmacpherson/tenforty/blob/main/docs/irs-validation.md
[solver-steps]: https://github.com/mmacpherson/tenforty/blob/main/docs/exact-solver-runtime.md#when-the-output-steps-over-the-target
