"""Estimate public federal fields from scalar arguments, without household evidence."""

from dataclasses import replace
from functools import cache

from pydantic import ValidationError

from tenforty import UnsupportedReturnError
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.development_preparation import (
    _AMOUNTS,
    _BUSINESS_LIMIT_INPUTS,
    _GAINS,
    _RETIREMENT,
    SCALAR,
    BusinessPolicy,
    _cents,
    _credit_count,
    _ordinary,
    _OrdinaryWithScheduleA,
    _refuse,
    _result,
)
from tests.fixtures.development_rates import (
    _all_rates,
    _blocked_increases,
    _gain_axes,
    _outputs,
    _planning_runtime,
    _rate,
)
from tests.fixtures.development_routing import PrivateRoutes, _validate, with_state
from tests.fixtures.projection_policy import RULES, SEPARATION_INPUTS, Estimate


@cache
def _year():
    return load_development_year(2026)


def _aggregate_inputs(v, estimate):
    wages = v["w2_income"]
    joint = v["filing_status"] == "Married/Joint"
    business = None
    if estimate.business:
        spouse_business = bool(v["spouse_self_employment_income"])
        business = BusinessPolicy(
            {},
            spouse_business=spouse_business,
            filer_business=not spouse_business
            or bool(v["filer_self_employment_income"]),
        )
    # The wage and Medicare totals use the first summand only. Each
    # Schedule SE reads its own covered wages directly from the split.
    spouse = 0 if joint else None
    facts = _OrdinaryWithScheduleA(
        {},
        wages,
        spouse,
        spouse,
        preferential=any(v[k] for k in _GAINS),
    )
    return facts, business


def _validate_projection(v):
    if type(v["year"]) is not int or v["year"] != 2026:
        _refuse("year", RULES["route"].treatment)
    for k in ("state_facts", "state_adjustment", "on_error"):
        if v[k] != SCALAR.parameters[k].default:
            _refuse(k, RULES["route"].treatment)
    if v["backend"] not in ("graph", "auto"):
        _refuse("backend", RULES["route"].treatment)
    if type(v["allow_unvalidated"]) is not bool:
        _refuse("allow_unvalidated", "requires a boolean")
    if (
        type(v["spouse_claimable_as_dependent"]) is not bool
        or v["spouse_claimable_as_dependent"]
    ):
        _refuse("spouse_claimable_as_dependent", RULES["claim"].treatment)
    for k in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
        if v[k] is None and k != "num_dependents":
            continue
        _credit_count(k, v[k])
    if type(v["qbi_is_sstb"]) is not bool:
        _refuse("qbi_is_sstb", "requires a boolean")
    for key in (
        "apart_last_six_months",
        "separation_agreement_or_decree",
        "separate_homes_at_year_end",
    ):
        if v[key] is not None and type(v[key]) is not bool:
            _refuse(key, "requires a boolean or None")
    if v["eitc_eligible"] is not None and type(v["eitc_eligible"]) is not bool:
        _refuse("eitc_eligible", "requires a boolean or None")
    if v["state"] is not None:
        try:
            PrivateRoutes.from_manifest(_year()).select(
                v["year"],
                v["state"],
                backend=v["backend"],
                allow_unvalidated=v["allow_unvalidated"],
            )
        except (ValueError, UnsupportedReturnError) as exc:
            _refuse("state", str(exc))
    try:
        _validate(v)
    except ValidationError as exc:
        error = exc.errors()[0]
        key = next(
            (k for k in sorted(v, key=len, reverse=True) if k in error["msg"]), "inputs"
        )
        _refuse((error["loc"] or (key,))[0], error["msg"])
    except ValueError as exc:
        _refuse(
            next(
                (k for k in sorted(v, key=len, reverse=True) if k in str(exc)), "inputs"
            ),
            str(exc),
        )


def _prepare_projection(*args, **kwargs):
    bound = SCALAR.bind(*args, **kwargs)
    supplied = set(bound.arguments)
    bound.apply_defaults()
    v = bound.arguments
    if v["qbi_is_sstb"] is None:
        supplied.discard("qbi_is_sstb")
        v["qbi_is_sstb"] = False
    _validate_projection(v)
    estimate = Estimate.resolve(v, supplied)

    facts, business = _aggregate_inputs(v, estimate)
    loaded = _year()
    retirement = (
        {} if any(v[k] is not None and v[k] != 0 for k in _RETIREMENT) else None
    )
    prepared = _ordinary(
        loaded, facts, v, business, retirement=retirement, estimate=estimate
    )
    prepared = replace(
        prepared,
        legacy_itemized=bool(v["itemized_deductions"]),
        check_business_type=estimate.require_type,
        eic_ineligible=estimate.eic is False,
        credit_outputs={
            "L27a": loaded.coverage["investment_eic"]["credit_outputs"]["L27a"]
        }
        if estimate.eic
        else {},
    )
    return v, estimate, with_state(loaded, v, prepared)


def _checked_projection(*args, **kwargs):
    """Share all admission checks, including decisions made by the exact graph."""
    v, estimate, prepared = _prepare_projection(*args, **kwargs)
    loaded = _year()
    outputs = {}
    if estimate.business:
        outputs["net"] = "us_form_8995_L2_total"
    if v["standard_or_itemized"] == "Auto" and (
        v["state_and_local_taxes"] or v["itemized_deductions"] or v["federal_itemized"]
    ):
        outputs["itemizes"] = "us_schedule_a_Selected"
    lines = (
        _evaluate_prepared(loaded, prepared, additional_outputs=outputs)
        if outputs
        else {}
    )
    if estimate.route and estimate.eic is None and not v["schedule_1_income"]:
        # BeforeBar applies both income screens independently of Rule 3.
        # An unknown count can use any of the three non-childless columns.
        count = v["num_eitc_children"]
        node = loaded.coverage["input_nodes"]["refunds_EICChildren"]

        def possible(n):
            candidate = replace(
                prepared, node_inputs=prepared.node_inputs | {node: float(n)}
            )
            return _evaluate_prepared(
                loaded, candidate, additional_outputs={"possible": "refunds_BeforeBar"}
            )["possible"]

        if not any(possible(n) for n in ((count,) if count else (1, 2, 3))):
            estimate.eic = False
            prepared = replace(prepared, eic_ineligible=True)
    net_qbi = lines.get("net", 0)
    if v["standard_or_itemized"] == "Itemized" or lines.get("itemizes"):
        estimate.used.discard("charity")
    else:
        estimate.used.add("charity")
    result = _result(loaded, prepared)
    return v, estimate, prepared, net_qbi, result


SEPARATION_FIELDS = frozenset(SEPARATION_INPUTS.values())


def state_credit_projection(federal, residence=None):
    """Pass each federal answer once, including facts held by older state adapters."""
    request = federal.copy()
    for name in SEPARATION_FIELDS:
        answer = (residence or {}).get(name)
        if answer is not None:
            if request.get(name) is not None and request[name] is not answer:
                _refuse(name, "conflicting state and federal answers")
            request[name] = answer
    v, estimate, prepared, _, result = _checked_projection(**request)
    if estimate.route and result.federal_earned_income_credit is None:
        _refuse(
            estimate.missing_eic_fact(v) or "schedule_1_income",
            "needed to determine the federal credit",
        )
    return v, estimate.route, prepared, result


def project_2026(*args, **kwargs):
    """Return the federal estimate with the released ordered record schema."""
    v, estimate, _, net_qbi, result = _checked_projection(*args, **kwargs)
    records = result.assumptions + estimate.records(v, net_qbi, result)
    return result.model_copy(
        update={"assumptions": tuple(sorted(records, key=lambda a: a.id))}
    )


project_2026.__signature__ = SCALAR


def _projection_axes(v, estimate, output):
    """Compose all raw writes for a dollar increase under scalar estimate rules."""
    wages = ["wages_First", "wages_FirstMed", "refunds_L18a"]
    axes = {k: [node] for k, node in (_AMOUNTS | _RETIREMENT).items()}
    axes["w2_income"] = None if estimate.missing_covered else wages
    axes["state_and_local_taxes"] = ["us_schedule_a_L5d"]
    if v["federal_itemized"] is None:
        axes["itemized_deductions"] = [
            "us_schedule_a_Other",
            "us_schedule_a_Alternative",
        ]
    _gain_axes(axes, v)
    if v["schedule_1_income"] < 0:
        axes["schedule_1_income"] = ["us_schedule_1_NetOther"]
    if output == "federal_earned_income_credit" and estimate.eic:
        axes["schedule_1_income"] = None
    split = v["filer_self_employment_income"] is not None and not estimate.unsplit_joint
    if split:
        for owner, line, se in (
            ("filer", "FirstBusiness", "us_schedule_se"),
            ("spouse", "SecondBusiness", "us_schedule_se_b"),
        ):
            profit = owner + "_self_employment_income"
            axes[profit] = ["us_schedule_1_" + line] if v[profit] else None
            axes[owner + "_social_security_wages"] = [se + "_L8a"]
    else:
        axes["self_employment_income"] = (
            ["us_schedule_1_FirstBusiness"] if estimate.business else None
        )
        if (
            estimate.business
            and not estimate.unsplit_joint
            and _cents("w2_income", v["w2_income"]) < 18_450_000
        ):
            wages.append("us_schedule_se_L8a")
    two = (
        split
        and v["filer_self_employment_income"]
        and v["spouse_self_employment_income"]
    )
    for name, node in _BUSINESS_LIMIT_INPUTS.items():
        axes[name] = [node] if estimate.business and not two else None
    for name in _blocked_increases(v):
        axes[name] = None
    names = _year().coverage["input_nodes"]
    return {
        k: None if nodes is None else [names[n] for n in nodes]
        for k, nodes in axes.items()
    }


def _rate_point(args, kwargs, output):
    v, estimate, prepared, _, _ = _checked_projection(*args, **kwargs)
    loaded = _year()
    if not isinstance(output, str):
        raise DevelopmentRefusalError(
            "Expected a named output", stage="rate", field="output"
        )
    if output == "federal_earned_income_credit" and prepared.eic_ineligible:
        nodes = []
    else:
        nodes = _outputs(loaded, prepared, output)
    exact = _planning_runtime(loaded, prepared, v)
    axes = _projection_axes(v, estimate, output)
    if not nodes:
        axes = {k: [] if seeds is not None else None for k, seeds in axes.items()}
    return exact, nodes, axes


def projected_marginal_rate(*args, wrt="w2_income", output="total_tax", **kwargs):
    """One exact planning tangent from the scalar projection."""
    exact, nodes, axes = _rate_point(args, kwargs, output)
    if not isinstance(wrt, str) or axes.get(wrt) is None:
        raise DevelopmentRefusalError(
            "Unavailable projection direction",
            stage="rate",
            field=wrt if isinstance(wrt, str) else "wrt",
        )
    return _rate(exact, nodes, wrt, axes[wrt])


def projected_marginal_rates(*args, output="total_tax", **kwargs):
    """One shared admitted point. None identifies an unavailable direction."""
    return _all_rates(*_rate_point(args, kwargs, output))
