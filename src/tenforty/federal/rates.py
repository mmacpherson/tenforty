"""Federal graph rates shared by scalar and worksheet requests."""

from tenforty.errors import GraphDirectionalError
from tenforty.federal.preparation import (
    _AMOUNTS,
    _GAINS,
    _RESULT_NODES,
    _cents,
)
from tenforty.federal.runtime import (
    DevelopmentRefusalError,
    _filing_status_to_runtime,
)
from tenforty.models import InterpretedTaxReturn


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
    if output not in InterpretedTaxReturn.model_fields:
        raise GraphDirectionalError(
            f"Unknown marginal rate output {output!r}",
            code="planning_rate_unavailable",
            stage="directional",
            identifier=output,
        )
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
        raise GraphDirectionalError(
            str(exc), code="planning_rate_unavailable", stage="directional", field=name
        ) from exc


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
            condition="lived_with_spouse",
        )
    return exact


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
