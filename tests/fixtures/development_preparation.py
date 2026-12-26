"""Exercise the scalar public argument contract against the private 2026 graph."""

from collections.abc import Iterator, Mapping
from dataclasses import dataclass, field
from decimal import Decimal
from inspect import signature
from itertools import product
from math import prod
from typing import Any, NoReturn

import polars as pl

from tenforty import core, evaluate_return, evaluate_returns
from tenforty.models import InterpretedTaxReturn
from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    LoadedDevelopmentYear,
    PreparedDevelopmentInputs,
    _evaluate_prepared,
    _exact_cents_or_none,
    _parse_amount,
    admit_and_prepare,
)


@dataclass(frozen=True)
class HouseholdFacts:
    """Additional facts needed to admit the ordinary wage households."""

    confirmations: Mapping[str, bool]
    exclusions: Mapping[str, bool]
    primary_box5: Decimal | float | int
    spouse_confirmations: Mapping[str, bool] = field(default_factory=dict)
    spouse_box1: Decimal | float | int | None = None
    spouse_box5: Decimal | float | int | None = None
    supplied_limit: Decimal | float | int | None = None


SCALAR = signature(evaluate_return)
HANDLED = frozenset(
    {
        "year",
        "filing_status",
        "backend",
        "standard_or_itemized",
        "w2_income",
        "taxable_interest",
        "ordinary_dividends",
        "num_dependents",
        "num_ctc_dependents",
    }
)

# Explicit neutral values prevent a new argument or changed default from
# silently claiming coverage. In particular, a supplied zero can mean a split.
NEUTRAL = {
    "state": None,
    "dependent_exemptions": 0.0,
    "qualified_dividends": 0.0,
    "short_term_capital_gains": 0.0,
    "long_term_capital_gains": 0.0,
    "self_employment_income": 0.0,
    "qbi_w2_wages": 0.0,
    "qbi_ubia": 0.0,
    "qbi_is_sstb": False,
    "rental_income": 0.0,
    "schedule_1_income": 0.0,
    "itemized_deductions": 0.0,
    "state_adjustment": 0.0,
    "incentive_stock_option_gains": 0.0,
    "on_error": "raise",
    "state_and_local_taxes": 0.0,
    "qualified_tips": 0.0,
    "qualified_overtime": 0.0,
    "vehicle_loan_interest": 0.0,
    "filer_65_or_older": False,
    "spouse_65_or_older": False,
    "filer_blind": False,
    "spouse_blind": False,
    "filer_self_employment_income": None,
    "spouse_self_employment_income": None,
    "filer_social_security_wages": None,
    "spouse_social_security_wages": None,
    "collectibles_gain": 0.0,
    "unrecaptured_section_1250_gain": 0.0,
    "filer_claimable_as_dependent": False,
    "spouse_claimable_as_dependent": False,
    "social_security_benefits": 0.0,
    "ira_distributions": 0.0,
    "taxable_ira_distributions": None,
    "pensions": 0.0,
    "taxable_pensions": None,
    "unemployment_compensation": 0.0,
    "lived_with_spouse": None,
    "tax_exempt_interest": 0.0,
    "num_eitc_children": None,
    "eitc_eligible": None,
    "federal_itemized": None,
    "state_facts": None,
    "allow_unvalidated": False,
}


def _refuse(name: str, reason: str) -> NoReturn:
    raise DevelopmentRefusalError(f"{name} {reason}", stage="prepare", field=name)


def _check_neutral(name: str, value: Any) -> None:
    if name not in NEUTRAL:
        _refuse(name, "has no 2026 preparation policy")
    expected = NEUTRAL[name]
    if isinstance(expected, float):
        value, _ = _parse_amount(value, field=name)
    elif type(value) is not type(expected):
        _refuse(name, f"requires {expected!r} in 2026")
    if value != expected:
        _refuse(name, f"requires {expected!r} in 2026")


def _cents(name: str, value: Any) -> int:
    amount, _ = _parse_amount(
        value, field=name, require_nonnegative=True, require_whole_cents=True
    )
    cents = _exact_cents_or_none(amount)
    assert cents is not None
    return cents


def _boxes(facts: HouseholdFacts, status: str, wages: Any) -> dict:
    total = _cents("w2_income", wages)
    if status != "Married/Joint":
        if facts.spouse_box1 is not None or facts.spouse_box5 is not None:
            _refuse("filing_status", "does not admit spouse wages")
        return {"primary": {1: wages, 5: facts.primary_box5}}
    spouse = _cents("spouse_box1", facts.spouse_box1)
    if spouse > total:
        _refuse("w2_income", "is below spouse_box1")
    return {
        "primary": {1: Decimal(f"{total - spouse}e-2"), 5: facts.primary_box5},
        "spouse": {1: facts.spouse_box1, 5: facts.spouse_box5},
    }


def _variant(facts: HouseholdFacts, values: dict) -> tuple[str | None, dict]:
    status = values["filing_status"]
    count = values["num_dependents"]
    children = values["num_ctc_dependents"]
    if type(count) is not int or count < 0:
        _refuse("num_dependents", "must be a nonnegative integer")
    if children is not None and (
        type(children) is not int or not 0 <= children <= count
    ):
        _refuse(
            "num_ctc_dependents", "must be an integer between zero and num_dependents"
        )
    for name in ("taxable_interest", "ordinary_dividends"):
        if _cents(name, values[name]) and (
            count or status not in ("Single", "Married/Joint")
        ):
            _refuse(
                name,
                "requires the Single or joint investment household without dependents",
            )
    if count:
        if status == "Married/Sep":
            _refuse("num_dependents", "is outside the separate household")
        if children is None:
            _refuse("num_ctc_dependents", "must be explicit for a dependent household")
        if status == "Widow(er)" and children != count:
            _refuse(
                "num_ctc_dependents",
                "must cover every dependent in the survivor household",
            )
        if facts.supplied_limit is None:
            _refuse(
                "supplied_limit", "is required for provisional Schedule 8812 line 13"
            )
        return "dependents", {
            "return": {
                "qualifying_children": children,
                "other_dependents": count - children,
                "supplied_limit": facts.supplied_limit,
            }
        }
    if facts.supplied_limit is not None:
        _refuse("supplied_limit", "requires dependents")
    if status in ("Head_of_House", "Widow(er)"):
        _refuse("num_dependents", "must be positive for this household")
    if values["taxable_interest"] or values["ordinary_dividends"]:
        return "interest_dividends", {
            "return": {
                name: values[name]
                for name in (
                    "taxable_interest",
                    "ordinary_dividends",
                    "qualified_dividends",
                )
            }
        }
    return None, {}


def _prepare(
    loaded: LoadedDevelopmentYear, facts: HouseholdFacts, values: dict
) -> PreparedDevelopmentInputs:
    if not isinstance(facts, HouseholdFacts):
        _refuse("facts", "requires explicit household facts")
    for name, value in values.items():
        if name not in HANDLED:
            _check_neutral(name, value)
    if (
        loaded.year != 2026
        or type(values["year"]) is not int
        or values["year"] != loaded.year
    ):
        _refuse("year", "must explicitly select 2026")
    if values["backend"] not in ("auto", "graph"):
        _refuse("backend", "must select auto or graph")
    if values["standard_or_itemized"] not in ("Auto", "Standard"):
        _refuse("standard_or_itemized", "must select Auto or Standard")
    status = values["filing_status"]
    if not isinstance(status, str) or status not in {
        h["filing_status"] for h in loaded.coverage["households"]
    }:
        _refuse("filing_status", "has no household")
    variant, amounts = _variant(facts, values)
    request = DevelopmentReturnRequest(
        filing_status=status,
        route="Ordinary",
        variant=variant,
        confirmations=facts.confirmations,
        exclusions=facts.exclusions,
        spouse_confirmations=facts.spouse_confirmations,
        w2_boxes=_boxes(facts, status, values["w2_income"]),
        variant_amounts=amounts,
    )
    return admit_and_prepare(loaded, request)


_RESULT_NODES = {
    "agi": "us_1040_L11a_agi",
    "taxable": "us_1040_L15_taxable_income",
    "bracket": "us_1040_L15BracketRate_ordinary_bracket_rate",
    "qbi": "se_scope_Supplied",
    "amt": "us_form_6251_A11",
    "se": "us_schedule_2_L4_se_tax",
    "medicare_wages": "us_form_8959_L12_additional_medicare_wages_rrta",
    "medicare_se": "us_form_8959_L18_additional_medicare_se",
    "children": "us_form_8812_L14_credit",
}


def _result(
    loaded: LoadedDevelopmentYear, prepared: PreparedDevelopmentInputs
) -> InterpretedTaxReturn:
    lines = _evaluate_prepared(loaded, prepared, additional_outputs=_RESULT_NODES)
    tax = lines["L24a"]
    # The wage variants require actual box 5 and explicit child counts.
    # Their investment scope excludes NIIT and their EIC inputs are unset.
    return InterpretedTaxReturn(
        total_tax=tax,
        federal_total_tax=tax,
        federal_adjusted_gross_income=lines["agi"],
        federal_taxable_income=lines["taxable"],
        federal_tax_bracket=100 * lines["bracket"],
        federal_effective_tax_rate=core._effective_rate(tax, lines["taxable"]),
        federal_qbi_deduction=lines["qbi"],
        federal_amt=lines["amt"],
        federal_se_tax=lines["se"],
        federal_niit=0,
        federal_additional_medicare_tax=lines["medicare_wages"] + lines["medicare_se"],
        federal_child_tax_credit=lines["children"],
        federal_earned_income_credit=None,
        assumptions=(),
    )


def result_2026(
    loaded: LoadedDevelopmentYear, facts: HouseholdFacts, /, *args, **kwargs
) -> InterpretedTaxReturn:
    """Bind the released scalar signature and map a private return to its result model."""
    bound = SCALAR.bind(*args, **kwargs)
    bound.apply_defaults()
    return _result(loaded, _prepare(loaded, facts, bound.arguments))


def evaluate_2026(
    loaded: LoadedDevelopmentYear, facts: HouseholdFacts, /, *args, **kwargs
) -> dict[str, float]:
    """Return the admitted total for the line-based fixture replays."""
    return {"L24a": result_2026(loaded, facts, *args, **kwargs).federal_total_tax}


class BatchRefusal(DevelopmentRefusalError):
    """A failure at the original zero-based row in the requested order."""

    def __init__(self, index: int, cause: DevelopmentRefusalError):
        """Preserve the original stage and field."""
        super().__init__(
            f"Row {index}: {cause.reason}", stage=cause.stage, field=cause.field
        )
        self.row_index = index


_BATCH = signature(evaluate_returns)
_CONTROLS = {"mode", "backend", "on_error", "allow_unvalidated", "state_facts"}


def _rows(values: dict) -> tuple[int, Iterator[dict]]:
    mode = values["mode"]
    controls = {name: values[name] for name in _CONTROLS - {"mode"}}
    if mode not in ("zip", "cross"):
        _refuse("mode", "must select zip or cross")
    if controls["backend"] not in ("auto", "graph"):
        _refuse("backend", "must select auto or graph")
    for name in ("allow_unvalidated", "on_error", "state_facts"):
        _check_neutral(name, controls[name])
    axes = {
        name: value if isinstance(value, list) else [value]
        for name, value in values.items()
        if name not in _CONTROLS
    }
    if mode == "cross":
        size = prod(map(len, axes.values()))
        combinations = product(*axes.values())
    else:
        lengths = {name: len(axis) for name, axis in axes.items() if len(axis) != 1}
        if len(set(lengths.values())) > 1:
            detail = ", ".join(f"{k}={v}" for k, v in sorted(lengths.items()))
            raise ValueError(
                f"All list inputs must have the same length, got: {detail}"
            )
        size = next(iter(lengths.values()), 1)
        combinations = zip(
            *(axis * size if len(axis) == 1 else axis for axis in axes.values()),
            strict=True,
        )
    return size, (dict(zip(axes, row, strict=True)) | controls for row in combinations)


def _frame_row(values: dict, result: InterpretedTaxReturn) -> dict:
    # The released year converter intentionally excludes development years.
    echo = values | core._federal_itemized_echo(values)
    row = {
        name: core._COLUMN_CONVERTERS[name](echo[name])
        for name in core._INPUT_COLUMNS
        if name != "year"
    }
    row["year"] = values["year"]
    row.update(result.model_dump(exclude={"assumptions"}))
    row["assumptions"] = (
        None
        if result.assumptions is None
        else [a.to_json() for a in result.assumptions]
    )
    return row


def evaluate_returns_2026(
    loaded: LoadedDevelopmentYear,
    facts: HouseholdFacts | list[HouseholdFacts],
    /,
    *args,
    **kwargs,
) -> pl.DataFrame:
    """Apply one household or a fact bundle per expanded row, in request order."""
    bound = _BATCH.bind(*args, **kwargs)
    bound.apply_defaults()
    size, rows = _rows(bound.arguments)
    if not size:
        # No row will run admission. Still enforce year selection and the
        # unsupported-input policy for every supplied axis.
        years = bound.arguments["year"]
        for year in years if isinstance(years, list) else [years]:
            if type(year) is not int or year != 2026 or loaded.year != year:
                _refuse("year", "must explicitly select 2026")
        for name, value in bound.arguments.items():
            if name not in HANDLED and name not in _CONTROLS:
                for entry in value if isinstance(value, list) else [value]:
                    _check_neutral(name, entry)
    if isinstance(facts, list) and len(facts) != size:
        _refuse("facts", f"requires one entry per expanded row ({size})")
    prepared = []
    for index, values in enumerate(rows):
        household = facts[index] if isinstance(facts, list) else facts
        try:
            prepared.append((values, _prepare(loaded, household, values)))
        except DevelopmentRefusalError as error:
            raise BatchRefusal(index, error) from error

    results = []
    for index, (values, inputs) in enumerate(prepared):
        try:
            results.append(_frame_row(values, _result(loaded, inputs)))
        except DevelopmentRefusalError as error:
            raise BatchRefusal(index, error) from error
    return pl.DataFrame(results, schema=core.BATCH_SCHEMA)
