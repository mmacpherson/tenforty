# tenforty

[![GitHub Actions](https://github.com/mmacpherson/tenforty/actions/workflows/ci.yml/badge.svg)](https://github.com/mmacpherson/tenforty/actions/workflows/ci.yml)
[![PyPI](https://img.shields.io/pypi/v/tenforty.svg)](https://pypi.org/project/tenforty/)
[![Python Version](https://img.shields.io/pypi/pyversions/tenforty.svg)](https://pypi.org/project/tenforty/)
[![License](https://img.shields.io/github/license/mmacpherson/tenforty.svg)](https://github.com/mmacpherson/tenforty/blob/main/LICENSE.txt)

`tenforty` is a Python library that computes US federal and state income tax
returns. Give it a filing status and some income, and it tells you what you
owe, federal and state. Give it lists of values, and it gives
you a table of what-if scenarios.

You can try it in your browser first:
[![Try In Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/mmacpherson/tenforty/blob/main/notebooks/tenforty_Package_Demo.ipynb)

`tenforty` is for information and education. It does not give tax advice, and
its results are estimates, not a filing.


## Install

```sh
pip install tenforty
```

Python 3.10–3.15 on Linux, macOS and Windows. [Installation](./docs/installation.md)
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

Other income goes in its own input, such as `taxable_interest`,
`ordinary_dividends`, `long_term_capital_gains` or `self_employment_income`.
The result also has adjusted gross income, taxable income, tax brackets,
effective rates and credits for both returns; `result.model_dump()` shows them
all. The [API reference](./docs/api-reference.md) lists every input and result
field.

### What tenforty assumed

Some things that change your tax can't be read from these inputs, such as
whether you rent your home. When `tenforty` has to assume something, it says
so in `result.assumptions`:

``` python
[assumption.id for assumption in result.assumptions]
```

<!-- readme-output: value -->
``` python
['ca.form_540.line_46.renters_credit_not_claimed', 'ca.schedule_ca.line_1.federal_wages']
```

Each assumption's `text` explains the choice in plain words and says which
input replaces it. Here, California's renter's credit was not claimed, and
California wages were taken to equal federal wages. The
[California page](./docs/states/CA.md) explains both.


## Compare many scenarios at once

`evaluate_returns` takes a list for any input and computes every combination,
returning a [polars](https://pola.rs) dataframe (call `.to_pandas()` for
pandas). Here is a small tax table over wages:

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
them. [Examples](./docs/examples.md) plots tax against income, year, capital
gains and stock options.


## How much will the next dollar cost?

`marginal_rate` gives the tax on one more dollar of an input, as a fraction.
A single filer in California earning $120,000 pays about 33 cents of federal
and state tax on the next dollar of wages:

``` python
from tenforty import marginal_rate

marginal_rate(year=2025, state="CA", w2_income=120_000)
```

<!-- readme-output: value -->
``` python
0.333
```

Pass `wrt="long_term_capital_gains"` (or any other dollar input) for a
different input, or use `marginal_rates` to get every input at once.
[Where autodiff helps tax analysis](./docs/autodiff-applications.md) works
through larger planning examples.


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
[Itemized deductions](./docs/itemized-deductions.md) explains both amounts and
how states treat them.


## Choosing the calculation engine

`tenforty` has two engines. One wraps
[Open Tax Solver](https://opentaxsolver.sourceforge.net/) (OTS), a
long-running open-source tax program, and covers 2018–2025. The other is
`tenforty`'s own engine, the graph backend, which covers 2024 and 2025 and
more states, and is the one behind `marginal_rate` and `solve_for_income`.

By default, returns are computed on OTS when it is installed. Pass
`backend="auto"` to use the graph engine for every 2024–2025 return it
supports and OTS for the rest. Illinois, Indiana, Maine, Michigan and
Mississippi need it, because only the graph engine computes them:

``` python
from tenforty import evaluate_return

evaluate_return(year=2025, state="IL", w2_income=100_000, backend="auto").state_total_tax
```

<!-- readme-output: value -->
``` python
4809.0
```

[Backends](./docs/backends.md) says which engine computes each return and how
the two differ.


## Facts only some states need

A few state rules turn on a fact the general inputs can't show. Ohio's joint
filing credit, for example, depends on whether each spouse has income of their
own. You pass such facts with `state_facts`:

``` python
from tenforty import evaluate_return
from tenforty.state_facts import OH

evaluate_return(
    year=2025,
    state="OH",
    filing_status="Married/Joint",
    w2_income=90_000,
    backend="auto",
    state_facts=OH(spouses_both_have_qualifying_income=True),
).state_total_tax
```

<!-- readme-output: value -->
``` python
1896.0
```

The graph engine reads state facts. Where no safe default exists, it raises an
error naming the fact you need, instead of guessing. That happens for every
Indiana return (`state_facts.IN(county_code=...)`), for married couples filing
jointly in Ohio (`state_facts.OH(spouses_both_have_qualifying_income=...)`),
Virginia (`state_facts.VA(spouse_virginia_adjusted_gross_income=...)`) and
Mississippi
(`state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)`),
for a married couple filing separately in North Carolina
(`state_facts.NC(spouse_claims_itemized_deductions=...)`), and for a qualifying
surviving spouse in Mississippi (`state_facts.MS(head_of_family_eligible=...)`).
[State facts](./docs/state-facts.md) lists every fact.


## What is covered

- **Tax years:** federal returns for 2018–2025.
- **States, 2024–2025:** [Arizona](./docs/states/AZ.md),
  [California](./docs/states/CA.md), [Illinois](./docs/states/IL.md),
  [Indiana](./docs/states/IN.md), [Maine](./docs/states/ME.md),
  [Massachusetts](./docs/states/MA.md), [Michigan](./docs/states/MI.md),
  [Mississippi](./docs/states/MS.md), [New Jersey](./docs/states/NJ.md),
  [New York](./docs/states/NY.md), [North Carolina](./docs/states/NC.md),
  [Ohio](./docs/states/OH.md), [Oregon](./docs/states/OR.md),
  [Pennsylvania](./docs/states/PA.md) and [Virginia](./docs/states/VA.md),
  plus AK, FL, NV, SD, TN, TX, WA and WY, which have no state income tax.
  Each state's page says what its results mean and what it needs from you.
  Five of them need `backend="auto"`, as shown above.
- **States, earlier years:** those Open Tax Solver covered that year.
- **Other states:** the graph engine has forms for every state and DC, but
  the rest are not yet validated, so it computes them only when you pass
  `backend="graph", allow_unvalidated=True`.
- **Income and credits:** wages, interest, dividends, capital gains,
  self-employment and business income, rental income, incentive stock options,
  and the child tax credit, among others; see the
  [API reference](./docs/api-reference.md).


## Limitations

- The Net Investment Income Tax and Additional Medicare Tax are computed for
  2024 and 2025 only. Earlier years report them as zero, which understates
  the total tax if they apply to you.
- How thoroughly results are checked varies by state and income type. The
  [evidence summary](./docs/evidence-summary.md) says what is checked against
  independent published values for each kind of return.


## Previewing your own return with a coding agent

A practical way to use `tenforty` on your own taxes is to let a coding agent
map your figures onto its inputs and run the return.
[Previewing your own return](./docs/coding-agent.md) covers privacy, what to
share, and a prompt to start from.


## More documentation

- [API reference](./docs/api-reference.md): every input, result field and
  batch column.
- [Backends](./docs/backends.md): which engine computes which return.
- [Error handling](./docs/error-handling.md): exceptions and the `on_error`
  policies.
- [Migrating between backends](./docs/migrating-to-graph-default.md): what
  changes when you move from OTS to the graph engine.
- [Related projects](./docs/related-projects.md): Tax-Calculator, TAXSIM and
  PolicyEngine, built for policy research, and how `tenforty` differs.
- [A blog post](https://finedataproducts.com/posts/2024-03-10-tax-scenarios-with-ai/)
  on the ideas behind `tenforty`.


## Contributing

Contributions are welcome. See the [Contributing Guidelines](CONTRIBUTING.md),
the [Development Guide](./docs/develop.md) and the
[IRS validation](./docs/irs-validation.md) record of how tests use official
sources.


## License and acknowledgments

`tenforty` is released under the MIT License. It relies on the
[Open Tax Solver](https://opentaxsolver.sourceforge.net/) project for much of
its tax computation.
