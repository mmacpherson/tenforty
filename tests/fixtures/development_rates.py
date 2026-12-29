"""Private 2026 planning rates. Values and admission always use exact arithmetic."""

from dataclasses import dataclass

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _filing_status_to_runtime,
)
from tests.fixtures.development_preparation import (
    _AMOUNTS,
    _BUSINESS_LIMIT_INPUTS,
    _GAINS,
    _RESULT_NODES,
    _RETIREMENT,
    SCALAR,
    BusinessPolicy,
    CombinedFacts,
    FamilyCredits,
    _cents,
)
from tests.fixtures.development_routing import PrivateRoutes


def _blocked_increases(values):
    """Positive moves that violate the return's fixed facts on either path."""

    def cents(name):
        return _cents(name, values[name])

    separate = values["filing_status"] == "Married/Sep"
    if separate or cents("qualified_tips") + cents("qualified_overtime") >= cents(
        "w2_income"
    ):
        yield "qualified_tips"
        yield "qualified_overtime"
    if (
        values["short_term_capital_gains"] < 0
        or values["long_term_capital_gains"] <= 0
        or (
            cents("collectibles_gain") + cents("unrecaptured_section_1250_gain")
            >= cents("long_term_capital_gains")
        )
    ):
        yield "collectibles_gain"
        yield "unrecaptured_section_1250_gain"
    if values["filer_claimable_as_dependent"]:
        yield "schedule_1_income"
        yield "social_security_benefits"
        yield "incentive_stock_option_gains"
    if separate and values["lived_with_spouse"] is None:
        yield "social_security_benefits"
    for gross in ("pensions", "ira_distributions"):
        taxable = "taxable_" + gross
        if values[taxable] is None:
            yield gross
            yield taxable
        elif cents(taxable) == cents(gross):
            yield taxable


def _excluded(groups, values):
    yield from _blocked_increases(values)
    # A first SSA-1099 requires new confirmations on the explicit path.
    if not values["social_security_benefits"]:
        yield "social_security_benefits"
    eic = groups.investment_eic
    if eic is None:
        return
    if not isinstance(eic, FamilyCredits) or eic.chain is not None:
        yield from (
            "qualified_tips",
            "qualified_overtime",
            "vehicle_loan_interest",
            "collectibles_gain",
            "unrecaptured_section_1250_gain",
        )
    if not isinstance(eic, FamilyCredits):
        yield "schedule_1_income"
        yield "incentive_stock_option_gains"
    elif eic.chain is not None:
        yield from (
            "rental_income",
            "schedule_1_income",
            "taxable_interest",
            "tax_exempt_interest",
            "ordinary_dividends",
            *_GAINS,
        )


def _gain_axes(axes, values):
    axes.update({k: [v] for k, v in _GAINS.items()})
    # Total dividends are max(ordinary, qualified). At equality, either
    # increasing argument raises the total.
    ordinary = _cents("ordinary_dividends", values["ordinary_dividends"])
    qualified = _cents("qualified_dividends", values["qualified_dividends"])
    if qualified >= ordinary:
        axes["qualified_dividends"].append(_AMOUNTS["ordinary_dividends"])
    if qualified > ordinary:
        axes["ordinary_dividends"] = []


def _axes(loaded, facts, values):
    """Increase primary boxes 1 and 5 together, keeping the spouse fixed.

    Gross and taxable distributions move independently. Legacy itemized
    dollars move both the regular and AMT amounts.
    """
    groups = (
        facts if isinstance(facts, CombinedFacts) else CombinedFacts.from_legacy(facts)
    )
    joint = values["filing_status"] == "Married/Joint"
    wages = ["wages_First", "wages_FirstMed"]
    axes = {"w2_income": wages}
    if groups.investment_eic or (
        groups.retirement is not None and values["num_dependents"]
    ):
        wages.append("refunds_L18a")
    if groups.ordinary is not None and (
        groups.business is None or isinstance(groups.business, BusinessPolicy)
    ):
        axes.update({k: [v] for k, v in _AMOUNTS.items()})
        if values["schedule_1_income"] < 0:
            axes["schedule_1_income"] = ["us_schedule_1_NetOther"]
    if groups.household and (
        values["taxable_interest"] or values["ordinary_dividends"]
    ):
        for name in ("ordinary_dividends", "taxable_interest"):
            axes[name] = [_AMOUNTS[name]]
    if groups.itemized is not None and (
        groups.business is None or isinstance(groups.business, BusinessPolicy)
    ):
        axes["state_and_local_taxes"] = ["us_schedule_a_L5d"]
        axes["incentive_stock_option_gains"] = [
            _AMOUNTS["incentive_stock_option_gains"]
        ]
        if values["federal_itemized"] is None:
            axes["itemized_deductions"] = [
                "us_schedule_a_Other",
                "us_schedule_a_Alternative",
            ]
    if groups.gains is not None:
        _gain_axes(axes, values)
    if groups.retirement is not None:
        axes.update({k: [v] for k, v in _RETIREMENT.items() if values[k] is not None})
    policy = groups.business
    extension = isinstance(policy, BusinessPolicy)
    if extension or (policy is not None and groups.ordinary is None):
        if joint:
            if not extension or policy.filer_business:
                axes["filer_self_employment_income"] = ["us_schedule_1_FirstBusiness"]
            if not extension or policy.spouse_business:
                axes["spouse_self_employment_income"] = ["us_schedule_1_SecondBusiness"]
            if groups.investment_eic:
                if (
                    _cents("w2_income", values["w2_income"])
                    - _cents("spouse_box1", groups.owners.spouse_box1)
                    < 18_450_000
                ):
                    wages.append("us_schedule_se_L8a")
            else:
                axes["filer_social_security_wages"] = ["us_schedule_se_L8a"]
                axes["spouse_social_security_wages"] = ["us_schedule_se_b_L8a"]
        else:
            axes["self_employment_income"] = ["us_schedule_1_FirstBusiness"]
            if _cents("w2_income", values["w2_income"]) < 18_450_000:
                wages.append("us_schedule_se_L8a")
        if (
            extension
            and not policy.two_businesses
            and all(
                policy.confirmations.get(c)
                for c in loaded.coverage["business_extension"]["property_confirmations"]
            )
        ):
            axes.update({k: [v] for k, v in _BUSINESS_LIMIT_INPUTS.items()})
    for excluded in _excluded(groups, values):
        axes.pop(excluded, None)
    names = loaded.coverage["input_nodes"]
    return {name: [names[node] for node in nodes] for name, nodes in axes.items()}


def _outputs(loaded, prepared, output):
    if prepared.state_tax_node:
        if output == "state_total_tax":
            return [prepared.state_tax_node]
        if output == "total_tax":
            return [loaded.coverage["output"]["node"], prepared.state_tax_node]
    if output in ("total_tax", "federal_total_tax"):
        return [loaded.coverage["output"]["node"]]
    if output == "federal_earned_income_credit" and "L27a" in prepared.credit_outputs:
        return [prepared.credit_outputs["L27a"]]
    keys = {
        "federal_adjusted_gross_income": ["agi"],
        "federal_taxable_income": ["taxable"],
        "federal_qbi_deduction": ["qbi"],
        "federal_child_tax_credit": ["children"],
        "federal_amt": ["amt"],
        "federal_niit": ["niit"],
        "federal_se_tax": ["se"],
        "federal_additional_medicare_tax": ["medicare_wages", "medicare_se"],
    }
    if output not in keys:
        raise DevelopmentRefusalError(
            "Unavailable rate output", stage="rate", field=output
        )
    return [_RESULT_NODES[k] for k in keys[output]]


def _rate(exact, outputs, name, seeds):
    if not seeds:
        return 0.0
    try:
        return exact._planning_rate(outputs, seeds)
    except (ValueError, OverflowError) as exc:
        raise DevelopmentRefusalError(str(exc), stage="rate", field=name) from exc


def _planning_runtime(loaded, prepared, values):
    status = _filing_status_to_runtime(prepared.filing_status)
    exact = loaded.graph.runtime(status)
    for node, value in prepared.node_inputs.items():
        exact.set(node, value)
    if (
        prepared.filing_status == "Married/Sep"
        and values["filer_65_or_older"]
        and values["lived_with_spouse"] is None
        and exact.eval("us_schedule_r_L17_half") < 3750
    ):
        raise DevelopmentRefusalError(
            "Schedule R can affect a rate even with zero tax",
            stage="rate",
            field="lived_with_spouse",
        )
    return exact


def _point(loaded, facts, args, kwargs, output, wrt):
    bound = SCALAR.bind(*args, **kwargs)
    supplied = frozenset(bound.arguments)
    bound.apply_defaults()
    routes = PrivateRoutes.from_manifest(loaded)
    prepared = routes.prepare_scalar(facts, bound.arguments, supplied)
    _evaluate_prepared(loaded, prepared)
    outputs = _outputs(loaded, prepared, output)
    axes = _axes(loaded, facts, bound.arguments)
    exact = _planning_runtime(loaded, prepared, bound.arguments)
    # Zero QBI needs no business type for value, but a positive profit
    # would require one at or above the 8995-A threshold.
    if (
        prepared.check_business_type
        and exact.eval("us_form_8995_L2_total") == 0
        and exact.eval("us_form_8995_L11_before") >= exact.eval("us_form_8995_A21")
    ):
        for name in tuple(axes):
            if name.endswith("self_employment_income"):
                del axes[name]
    if wrt is not None and wrt not in axes:
        raise DevelopmentRefusalError("Unavailable rate axis", stage="rate", field=wrt)
    return prepared, exact, outputs, axes


@dataclass(frozen=True)
class RateDiagnostic:
    """Planning slopes and NodeIds with unequal decision records."""

    exact: float
    floating: float
    differences: frozenset[int]


def diagnose_rate_2026(
    loaded, facts, /, *args, wrt="w2_income", output="total_tax", **kwargs
) -> RateDiagnostic:
    """Compare both passes on identical assignments, only when requested."""
    from tenforty.graphlib import Runtime

    prepared, exact, outputs, axes = _point(loaded, facts, args, kwargs, output, wrt)
    seeds = axes[wrt]
    if not seeds:
        return RateDiagnostic(0.0, 0.0, frozenset())
    floating = Runtime(
        loaded.graph.inventory, _filing_status_to_runtime(prepared.filing_status)
    )
    for node, value in prepared.node_inputs.items():
        floating.set(node, value)
    differences = set()
    for node in outputs:
        left = exact._decision_trace(node, seeds)
        right = floating._decision_trace(node, seeds)
        differences.update(
            i for i in left.keys() | right.keys() if left.get(i) != right.get(i)
        )
    return RateDiagnostic(
        _rate(exact, outputs, wrt, seeds),
        sum(floating.gradient_multi(node, seeds) for node in outputs),
        frozenset(differences),
    )


def marginal_rate_2026(
    loaded, facts, /, *args, wrt="w2_income", output="total_tax", **kwargs
) -> float:
    """Compose the increasing direction before choosing branches at ties."""
    if not isinstance(wrt, str):
        raise DevelopmentRefusalError(
            "Expected a named axis", stage="rate", field="wrt"
        )
    _, exact, outputs, axes = _point(loaded, facts, args, kwargs, output, wrt)
    return _rate(exact, outputs, wrt, axes[wrt])


def marginal_rates_2026(
    loaded, facts, /, *args, output="total_tax", **kwargs
) -> dict[str, float | None]:
    """Share admission and runtime setup. None marks an evaluation failure on that axis."""
    _, exact, outputs, axes = _point(loaded, facts, args, kwargs, output, None)
    return _all_rates(exact, outputs, axes)


def _all_rates(exact, outputs, axes):
    rates = {}
    for name, seeds in axes.items():
        if seeds is None:
            rates[name] = None
            continue
        try:
            rates[name] = _rate(exact, outputs, name, seeds)
        except DevelopmentRefusalError:
            rates[name] = None
    return rates
