"""Exercise the scalar public argument contract against the private 2026 graph."""

from collections.abc import Iterator, Mapping
from dataclasses import replace
from inspect import signature
from itertools import product
from math import prod

import polars as pl

from tenforty import core, evaluate_returns
from tenforty.federal.preparation import _AMOUNTS as _AMOUNTS
from tenforty.federal.preparation import _BOXES as _BOXES
from tenforty.federal.preparation import _BUSINESS as _BUSINESS
from tenforty.federal.preparation import (
    _BUSINESS_LIMIT_INPUTS as _BUSINESS_LIMIT_INPUTS,
)
from tenforty.federal.preparation import _CLAIMABLE as _CLAIMABLE
from tenforty.federal.preparation import _GAINS as _GAINS
from tenforty.federal.preparation import _RESULT_NODES as _RESULT_NODES
from tenforty.federal.preparation import _RETIREMENT as _RETIREMENT
from tenforty.federal.preparation import NEUTRAL as NEUTRAL
from tenforty.federal.preparation import SCALAR as SCALAR
from tenforty.federal.preparation import ActiveBusinessFacts as ActiveBusinessFacts
from tenforty.federal.preparation import BusinessPolicy as BusinessPolicy
from tenforty.federal.preparation import CombinedFacts as CombinedFacts
from tenforty.federal.preparation import CreditChain as CreditChain
from tenforty.federal.preparation import Facts as Facts
from tenforty.federal.preparation import FamilyCredits as FamilyCredits
from tenforty.federal.preparation import Flags as Flags
from tenforty.federal.preparation import HouseholdFacts as HouseholdFacts
from tenforty.federal.preparation import HouseholdPolicy as HouseholdPolicy
from tenforty.federal.preparation import InvestmentEIC as InvestmentEIC
from tenforty.federal.preparation import ItemizedFacts as ItemizedFacts
from tenforty.federal.preparation import LegacyFacts as LegacyFacts
from tenforty.federal.preparation import OrdinaryFacts as OrdinaryFacts
from tenforty.federal.preparation import WageOwners as WageOwners
from tenforty.federal.preparation import _bind_facts as _bind_facts
from tenforty.federal.preparation import _boxes as _boxes
from tenforty.federal.preparation import _business_inputs as _business_inputs
from tenforty.federal.preparation import _cents as _cents
from tenforty.federal.preparation import _check_neutral as _check_neutral
from tenforty.federal.preparation import _claimable_policy as _claimable_policy
from tenforty.federal.preparation import _confirm_facts as _confirm_facts
from tenforty.federal.preparation import _credit_chain as _credit_chain
from tenforty.federal.preparation import _credit_count as _credit_count
from tenforty.federal.preparation import _credit_inputs as _credit_inputs
from tenforty.federal.preparation import _family_withholding as _family_withholding
from tenforty.federal.preparation import _has_gains as _has_gains
from tenforty.federal.preparation import _investment_credits as _investment_credits
from tenforty.federal.preparation import _ordinary as _ordinary
from tenforty.federal.preparation import (
    _OrdinaryWithScheduleA as _OrdinaryWithScheduleA,
)
from tenforty.federal.preparation import _PreferentialFacts as _PreferentialFacts
from tenforty.federal.preparation import _refuse as _refuse
from tenforty.federal.preparation import _result as _result
from tenforty.federal.preparation import _retirement_inputs as _retirement_inputs
from tenforty.federal.preparation import _schedule_a as _schedule_a
from tenforty.federal.preparation import _screen_business_loss as _screen_business_loss
from tenforty.federal.preparation import _separate_eic_barred as _separate_eic_barred
from tenforty.models import InterpretedTaxReturn
from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    LoadedDevelopmentYear,
    PreparedDevelopmentInputs,
    _check_all_true_flags,
    _parse_amount,
    admit_and_prepare,
)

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


ORDINARY = frozenset(
    {_CLAIMABLE, *_AMOUNTS, *_BOXES, "eitc_eligible", "lived_with_spouse"}
)


_ITEMIZED = frozenset(
    {
        "state_and_local_taxes",
        "federal_itemized",
        "itemized_deductions",
        "filer_65_or_older",
        "filer_blind",
        "incentive_stock_option_gains",
        "eitc_eligible",
    }
)


def _with_business(handled):
    return handled | _BUSINESS | {"qbi_is_sstb"} | _BUSINESS_LIMIT_INPUTS.keys()


def _handled(facts):
    if isinstance(facts, CombinedFacts) and facts.retirement is not None:
        return _handled(replace(facts, retirement=None)) | _RETIREMENT.keys()
    if isinstance(facts, CombinedFacts) and isinstance(facts.business, BusinessPolicy):
        return _with_business(_handled(replace(facts, business=None)))
    if _has_gains(facts) or (
        isinstance(facts, CombinedFacts) and facts.gains is not None
    ):
        itemizing = isinstance(facts, _OrdinaryWithScheduleA) or (
            isinstance(facts, CombinedFacts) and facts.itemized is not None
        )
        return HANDLED | ORDINARY | _GAINS.keys() | (_ITEMIZED if itemizing else set())
    if isinstance(facts, CombinedFacts):
        if facts.ordinary is not None:
            if facts.itemized is not None and facts.business is None:
                return HANDLED | ORDINARY | _ITEMIZED
            return HANDLED | ORDINARY
        if facts.business is not None:
            return HANDLED | _BUSINESS
        if facts.itemized is not None:
            return HANDLED | _ITEMIZED
        return HANDLED
    if isinstance(facts, _OrdinaryWithScheduleA):
        return HANDLED | ORDINARY | _ITEMIZED
    if isinstance(facts, ItemizedFacts):
        return HANDLED | _ITEMIZED
    if isinstance(facts, ActiveBusinessFacts):
        return HANDLED | _BUSINESS
    if isinstance(facts, OrdinaryFacts):
        return HANDLED | ORDINARY
    return HANDLED


def _itemized(
    loaded: LoadedDevelopmentYear, facts: ItemizedFacts, values: dict
) -> PreparedDevelopmentInputs:
    status = values["filing_status"]
    policy = loaded.coverage["itemized"]
    _confirm_facts(policy, facts, values)
    assignments = _schedule_a(facts, values)
    for name in ("taxable_interest", "ordinary_dividends"):
        if _cents(name, values[name]):
            _refuse(name, "outside the itemized household")
    boxes = _boxes(facts, status, values["w2_income"])
    wages = _cents("w2_income", values["w2_income"])
    iso = _cents("incentive_stock_option_gains", values["incentive_stock_option_gains"])

    assignments["us_form_6251_A2i"] = iso / 100
    for name in ("filer_65_or_older", "filer_blind"):
        if type(values[name]) is not bool:
            _refuse(name, "must be boolean")
        if values[name] and (
            wages < 6_000_000 or status not in ("Single", "Married/Joint")
        ):
            _refuse(name, "requires Single or Married/Joint wages of at least 60,000")
        assignments[_BOXES[name]] = int(values[name])
    for person, key in (("primary", "First"), ("spouse", "Second")):
        owner = boxes.get(person, {1: 0, 5: 0})
        amount = _cents(person + "_box1", owner[1])
        if _cents(person + "_box5", owner[5]) != amount:
            _refuse(person + "_box5", "must equal box 1 for this household")
        assignments["wages_" + key] = amount / 100
        assignments["wages_" + key + "Med"] = amount / 100
    return _bind_facts(loaded, status, policy, assignments)


def _business(
    loaded: LoadedDevelopmentYear, facts: ActiveBusinessFacts, values: dict
) -> PreparedDevelopmentInputs:
    status = values["filing_status"]
    policy = loaded.coverage["active_business"]
    _confirm_facts(policy, facts, values)
    for name in ("taxable_interest", "ordinary_dividends"):
        if _cents(name, values[name]):
            _refuse(name, "is outside the active business household")
    boxes = _boxes(facts, status, values["w2_income"])
    assignments = _business_inputs(boxes, status, values)
    return _bind_facts(loaded, status, policy, assignments)


def _resolve_groups(loaded, facts: CombinedFacts, values: dict) -> LegacyFacts:
    """Select one writer per input and require scoped confirmations."""
    owners = facts.owners
    if not isinstance(owners, WageOwners):
        _refuse("facts.owners", "requires wage owners")
    boxes = (owners.primary_box5, owners.spouse_box1, owners.spouse_box5)
    if facts.gains is not None:
        if (
            facts.ordinary is None
            or facts.household is not None
            or facts.business is not None
        ):
            _refuse(
                "facts.gains",
                "requires ordinary income without business or household groups",
            )
        policy = loaded.coverage[
            "preferential_itemized"
            if facts.itemized is not None
            else "preferential_income"
        ]
        _check_all_true_flags(
            facts.gains, tuple(policy["gain_confirmations"]), bucket="confirmations"
        )
        if facts.itemized is None:
            return _PreferentialFacts(facts.ordinary, *boxes)
    if facts.household is not None:
        policy = facts.household
        if not isinstance(policy, HouseholdPolicy) or any(
            group is not None
            for group in (facts.ordinary, facts.itemized, facts.business)
        ):
            _refuse("facts.household", "requires an isolated wage household")
        return HouseholdFacts(
            policy.confirmations,
            policy.exclusions,
            owners.primary_box5,
            policy.spouse_confirmations,
            owners.spouse_box1,
            owners.spouse_box5,
            policy.supplied_limit,
        )

    if facts.ordinary is not None:
        if facts.itemized is not None and facts.business is None:
            if not isinstance(facts.ordinary, Mapping) or not isinstance(
                facts.itemized, Mapping
            ):
                _refuse("facts.itemized", "requires two confirmation mappings")
            # The ordinary group owns status, ages and all exclusions shared
            # with Schedule A. The latter owns only its component evidence.
            policy = loaded.coverage[
                "preferential_itemized"
                if facts.gains is not None
                else "ordinary_itemized"
            ]
            _check_all_true_flags(
                facts.itemized,
                tuple(policy["deduction_confirmations"]),
                bucket="confirmations",
            )
            if facts.ordinary.keys() & facts.itemized.keys():
                _refuse("facts.itemized", "duplicate confirmation")
            return _OrdinaryWithScheduleA(
                dict(facts.ordinary) | dict(facts.itemized),
                *boxes,
                preferential=facts.gains is not None,
            )
        # Ordinary admission still checks every non-neutral argument. A second
        # group may contribute only confirmations consistent with that return.
        if facts.business is not None:
            for name in _AMOUNTS:
                if _parse_amount(values[name], field=name)[0]:
                    _refuse(name, "incompatible with the additional confirmations")
            if any(values[name] for name in _BOXES):
                _refuse("facts.business", "requires owners under 65 and not blind")
            _confirm_facts(
                loaded.coverage["active_business"],
                ActiveBusinessFacts(facts.business, *boxes),
                values,
            )
        if facts.itemized is not None:
            if not isinstance(facts.itemized, Mapping):
                _refuse("facts.itemized", "requires a confirmation mapping")
            if "SpouseItemizes" in facts.itemized:
                _refuse("facts.itemized", "spouse itemization changes the election")
            _confirm_facts(
                loaded.coverage["itemized"],
                ItemizedFacts(facts.itemized, *boxes),
                values,
            )
        return OrdinaryFacts(facts.ordinary, *boxes)
    if facts.business is not None:
        if facts.itemized is not None:
            _refuse("facts.itemized", "cannot yet combine with an active business")
        return ActiveBusinessFacts(facts.business, *boxes)
    if facts.itemized is not None:
        return ItemizedFacts(facts.itemized, *boxes)
    _refuse("facts", "requires at least one confirmed group")


def _prepare(
    loaded: LoadedDevelopmentYear,
    facts: Facts,
    values: dict,
    *,
    sstb_supplied: bool = True,
) -> PreparedDevelopmentInputs:
    if values["qbi_is_sstb"] is None:
        values = dict(values, qbi_is_sstb=False)
        sstb_supplied = False
    if (
        values["spouse_claimable_as_dependent"] is True
        and values["filing_status"] == "Married/Joint"
    ):
        _refuse(
            "spouse_claimable_as_dependent",
            "joint refund-only filing cannot be established",
        )
    business = None
    eic = None
    retirement = None
    if isinstance(facts, CombinedFacts):
        retirement = facts.retirement
        if retirement is not None and (
            facts.ordinary is None
            or facts.household is not None
            or (
                facts.investment_eic is not None
                and (
                    not isinstance(facts.investment_eic, FamilyCredits)
                    or facts.investment_eic.chain is not None
                )
            )
            or (
                facts.business is not None
                and not isinstance(facts.business, BusinessPolicy)
            )
        ):
            _refuse(
                "retirement",
                "requires ordinary facts with optional family credits outside the care and saver chain",
            )
        eic = facts.investment_eic
        if eic is not None:
            if (
                not isinstance(eic, InvestmentEIC)
                or facts.ordinary is None
                or facts.household is not None
            ):
                _refuse(
                    "investment_eic",
                    "requires ordinary income without a wage-only household",
                )
            if isinstance(eic, FamilyCredits):
                if eic.chain is not None and not isinstance(eic.chain, CreditChain):
                    _refuse("chain", "requires explicit care and saver facts")
                if facts.business is not None and not isinstance(
                    facts.business, BusinessPolicy
                ):
                    _refuse("facts.business", "requires an active business policy")
            elif (
                facts.gains is None
                or facts.business is not None
                or facts.itemized is not None
            ):
                _refuse(
                    "investment_eic",
                    "requires ordinary income and gains with the standard deduction",
                )
        if isinstance(facts.business, BusinessPolicy):
            if facts.ordinary is None or facts.household is not None:
                _refuse(
                    "facts.business",
                    "requires ordinary facts without household credits",
                )
            business = facts.business
            facts = replace(facts, business=None)
        facts = _resolve_groups(loaded, facts, values)
    if not isinstance(facts, (HouseholdFacts, OrdinaryFacts)):
        _refuse("facts", "requires explicit household facts")
    handled = _handled(facts)
    if retirement is not None:
        handled = handled | _RETIREMENT.keys()
    if eic is not None:
        handled = handled | {"num_eitc_children"}
    if business:
        handled = _with_business(handled)
    for name, value in values.items():
        if name not in handled:
            _check_neutral(name, value)
    if (
        loaded.year != 2026
        or type(values["year"]) is not int
        or values["year"] != loaded.year
    ):
        _refuse("year", "must explicitly select 2026")
    if values["backend"] not in ("auto", "graph"):
        _refuse("backend", "must select auto or graph")
    if not isinstance(facts, ItemizedFacts) and values["standard_or_itemized"] not in (
        "Auto",
        "Standard",
    ):
        _refuse("standard_or_itemized", "must select Auto or Standard")
    status = values["filing_status"]
    if not isinstance(status, str) or status not in {
        h["filing_status"] for h in loaded.coverage["households"]
    }:
        _refuse("filing_status", "has no household")
    if isinstance(facts, ItemizedFacts):
        prepared = (
            _ordinary(loaded, facts, values, business, eic, retirement)
            if isinstance(facts, _OrdinaryWithScheduleA)
            else _itemized(loaded, facts, values)
        )
        return replace(
            prepared,
            legacy_itemized=values["itemized_deductions"] != 0,
            check_business_type=business is not None and not sstb_supplied,
        )
    if isinstance(facts, ActiveBusinessFacts):
        return _business(loaded, facts, values)
    if isinstance(facts, OrdinaryFacts):
        return replace(
            _ordinary(loaded, facts, values, business, eic, retirement),
            check_business_type=business is not None and not sstb_supplied,
        )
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


def result_2026(
    loaded: LoadedDevelopmentYear, facts: Facts, /, *args, **kwargs
) -> InterpretedTaxReturn:
    """Bind the released scalar signature and map a private return to its result model."""
    bound = SCALAR.bind(*args, **kwargs)
    sstb_supplied = "qbi_is_sstb" in bound.arguments
    bound.apply_defaults()
    core.warn_legacy_itemized([bound.arguments["itemized_deductions"]])
    return _result(
        loaded, _prepare(loaded, facts, bound.arguments, sstb_supplied=sstb_supplied)
    )


def evaluate_2026(
    loaded: LoadedDevelopmentYear, facts: Facts, /, *args, **kwargs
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
    facts: Facts | list[Facts],
    /,
    *args,
    **kwargs,
) -> pl.DataFrame:
    """Apply one household or a fact bundle per expanded row, in request order."""
    bound = _BATCH.bind(*args, **kwargs)
    sstb_supplied = "qbi_is_sstb" in bound.arguments
    bound.apply_defaults()
    # The released batch contract excludes mixed formats across the entire
    # request, even when the two amounts occur on different zipped rows.
    legacy = bound.arguments["itemized_deductions"]
    legacy = legacy if isinstance(legacy, list) else [legacy]
    structured = bound.arguments["federal_itemized"]
    structured = structured if isinstance(structured, list) else [structured]
    if any(x is not None for x in structured) and any(x != 0 for x in legacy):
        _refuse(
            "itemized_deductions", "cannot be combined with federal_itemized in a batch"
        )
    core.warn_legacy_itemized(legacy)
    size, rows = _rows(bound.arguments)
    if not size:
        # No row will run admission. Still enforce year selection and the
        # unsupported-input policy for every supplied axis.
        years = bound.arguments["year"]
        for year in years if isinstance(years, list) else [years]:
            if type(year) is not int or year != 2026 or loaded.year != year:
                _refuse("year", "must explicitly select 2026")
        handled = _handled(facts)
        for name, value in bound.arguments.items():
            if name not in handled and name not in _CONTROLS:
                for entry in value if isinstance(value, list) else [value]:
                    _check_neutral(name, entry)
    if isinstance(facts, list) and len(facts) != size:
        _refuse("facts", f"requires one entry per expanded row ({size})")
    prepared = []
    for index, values in enumerate(rows):
        household = facts[index] if isinstance(facts, list) else facts
        try:
            prepared.append(
                (
                    values,
                    _prepare(loaded, household, values, sstb_supplied=sstb_supplied),
                )
            )
        except DevelopmentRefusalError as error:
            raise BatchRefusal(index, error) from error

    results = []
    for index, (values, inputs) in enumerate(prepared):
        try:
            results.append(_frame_row(values, _result(loaded, inputs)))
        except DevelopmentRefusalError as error:
            raise BatchRefusal(index, error) from error
    return pl.DataFrame(results, schema=core.BATCH_SCHEMA)
