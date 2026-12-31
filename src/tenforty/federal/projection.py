"""Estimate public federal fields from scalar arguments, without household evidence."""

import math
import sys
import warnings
from dataclasses import replace
from functools import cache

from pydantic import ValidationError

from tenforty import core, models, return_notices, state_facts
from tenforty.errors import GraphDirectionalError
from tenforty.federal import provisional
from tenforty.federal.policy import RULES, SEPARATION_INPUTS, Estimate
from tenforty.federal.preparation import (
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
from tenforty.federal.rates import (
    _all_rates,
    _blocked_increases,
    _check_planning_fact,
    _gain_axes,
    _outputs,
    _rate,
)
from tenforty.federal.refusals import MISSING, OUTSIDE, PENDING, public_errors
from tenforty.federal.runtime import (
    DevelopmentRefusalError,
    _bound_runtime,
    packaged_year,
)
from tenforty.federal.states import with_state
from tenforty.models import (
    FederalItemized,
    MarginalRateResult,
    MarginalRatesResult,
    ProvisionalRateWarning,
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
)


@cache
def _year():
    return packaged_year()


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
    core.validate_on_error(v["on_error"])
    if v["backend"] not in ("graph", "auto"):
        _refuse("backend", RULES["route"].treatment)
    try:
        core.refuse_aggregate_with_owner_split(v)
        row = TaxReturnInput(**{k: v[k] for k in TaxReturnInput.model_fields if k in v})
        core.require_modeled_special_rate_gains(row)
        if v["state_facts"] is not None:
            models = state_facts.normalize(v["state_facts"])
            rows = [state_facts.fact_row(2026, row.state, row.filing_status, "graph")]
            state_facts.check_projection(models, rows)
            core._check_routed_facts(models, rows)
        if row.state_adjustment:
            raise UnsupportedInputError(
                "The graph backend requires state_adjustment=0 for this return."
            )
    except ValidationError as exc:
        error = exc.errors()[0]
        if not error["loc"]:
            if (
                v["filing_status"] == "Widow(er)"
                and v["filer_claimable_as_dependent"] is True
            ):
                _refuse(
                    "filer_claimable_as_dependent",
                    "missing surviving-spouse worksheet amount",
                    condition="survivor_claim",
                )
            if v["filing_status"] == "Married/Joint":
                for owner, other in (("filer", "spouse"), ("spouse", "filer")):
                    key = owner + "_self_employment_income"
                    if (
                        v[key] is None
                        and v[other + "_self_employment_income"] is not None
                    ):
                        _refuse(key, "missing business share", condition=key)
            for gross in ("ira_distributions", "pensions"):
                taxable = "taxable_" + gross
                if v[gross] and v[taxable] is None:
                    _refuse(taxable, "missing taxable amount", condition=taxable)
                if not v[gross] and v[taxable]:
                    _refuse(gross, "missing gross amount", condition=gross)
        raise
    for key in ("allow_unvalidated", "spouse_claimable_as_dependent", "qbi_is_sstb"):
        if type(v[key]) is not bool:
            raise ValueError(f"{key} requires a boolean")
    if v["spouse_claimable_as_dependent"]:
        _refuse(
            "spouse_claimable_as_dependent",
            "claimable spouse",
            condition="spouse_claim",
        )
    for key in ("eitc_eligible", *SEPARATION_INPUTS.values()):
        if v[key] is not None and type(v[key]) is not bool:
            raise ValueError(f"{key} requires a boolean or None")
    for k in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
        if v[k] is not None or k == "num_dependents":
            _credit_count(k, v[k])


def _native_scalar(value):
    # NumPy is optional. A NumPy scalar implies its module is already loaded.
    np = sys.modules.get("numpy")
    if np is not None and isinstance(value, (np.bool_, np.integer, np.floating)):
        if isinstance(value, np.floating) and value.dtype.itemsize < 8:
            # Widening a float32 first adds binary noise to cent amounts.
            return float(str(value))
        value = value.item()
    if isinstance(value, float) and math.isfinite(value):
        rounded = round(value, 2)
        if abs(value - rounded) <= min(2 * math.ulp(value), 1e-8):
            return rounded
    return value


def _prepare_projection(*args, **kwargs):
    bound = SCALAR.bind(*args, **kwargs)
    supplied = set(bound.arguments)
    bound.apply_defaults()
    v = {key: _native_scalar(value) for key, value in bound.arguments.items()}
    if isinstance(item := v["federal_itemized"], FederalItemized):
        v["federal_itemized"] = item.model_copy(
            update={
                field: _native_scalar(getattr(item, field))
                for field in ("regular_tax", "amt")
            }
        )
    if v["qbi_is_sstb"] is None:
        supplied.discard("qbi_is_sstb")
        v["qbi_is_sstb"] = False
    _validate_projection(v)
    if v["dependent_exemptions"]:
        _refuse(
            "dependent_exemptions",
            "is unavailable for 2026. Use num_dependents for the federal count.",
        )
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


def _point(*args, **kwargs):
    """Check admission, select worksheets and bind one exact return."""
    v, estimate, prepared = _prepare_projection(*args, **kwargs)
    loaded = _year()
    exact = _bound_runtime(loaded, prepared)
    if estimate.eic is None and models.above_eic_limit(
        2026, v["filing_status"], exact.eval("us_1040_L11a_agi")
    ):
        estimate.eic = False
        prepared = replace(prepared, eic_ineligible=True)
    if estimate.route and estimate.eic is None and not v["schedule_1_income"]:
        count = v["num_eitc_children"]

        def possible(n):
            if count:
                return exact.eval("refunds_BeforeBar")
            candidate = replace(
                prepared,
                node_inputs=prepared.node_inputs | {"refunds_EICChildren": float(n)},
            )
            return _bound_runtime(loaded, candidate).eval("refunds_BeforeBar")

        if not any(possible(n) for n in ((count,) if count else (1, 2, 3))):
            estimate.eic = False
            prepared = replace(prepared, eic_ineligible=True)
    if (
        estimate.eic is None
        and not v["filer_claimable_as_dependent"]
        and v["eitc_eligible"] is None
    ):
        declared = v["num_eitc_children"]
        counts = (
            (declared,)
            if declared is not None
            else range(min(3, v["num_dependents"]), 0 if estimate.route else -1, -1)
        )
        for count in counts:
            probe = _bound_runtime(loaded, prepared)
            probe.set("refunds_EICChildren", min(3, count))
            if probe.eval("refunds_BeforeBar"):
                estimate.used.add("possible_credit")
                break
    result = _result(loaded, prepared, runtime=exact)
    net_qbi = exact.eval("us_form_8995_L2_total") if estimate.business else 0
    if exact.eval("us_schedule_a_Selected"):
        estimate.used.discard("charity")
    else:
        estimate.used.add("charity")
    return exact, (v, estimate, prepared, net_qbi, result)


def _checked_projection(*args, **kwargs):
    """Return the checked facts used by the state worksheets."""
    return _point(*args, **kwargs)[1]


def _material_notices(exact, point):
    """Screen for omissions on the chosen income and credit worksheets."""
    v, estimate, prepared, net_qbi, result = point
    yield from return_notices.household_notices(
        2026, v["filing_status"], v, result.federal_earned_income_credit
    )
    if v["num_dependents"] and exact.eval("refunds_L28_actc") > 0:
        yield return_notices.REFUNDABLE_CHILD
    if v["schedule_1_income"] < 0:
        yield return_notices.OTHER_LOSS
    if v["qualified_dividends"] > v["ordinary_dividends"]:
        yield return_notices.DIVIDEND_TOTAL
    if v["tax_exempt_interest"]:
        # Form 6251 adds both adjustments dollar for dollar before the
        # separate-filer adjustment. Test exposure on an isolated evaluator.
        probe = _bound_runtime(_year(), prepared)
        adjustment = (
            sum(
                _cents(name, v[name])
                for name in ("incentive_stock_option_gains", "tax_exempt_interest")
            )
            / 100
        )
        probe.set("us_form_6251_A2i", adjustment)
        if probe.eval("us_form_6251_A11") > 0:
            yield return_notices.NO_BOND_ADJUSTMENT
    if v["taxable_pensions"]:
        income = exact.eval("us_form_8960_L8_net")
        excess = exact.eval("us_form_8960_L15_excess")
        if excess > max(0, income) and v["taxable_pensions"] > -income:
            yield return_notices.QUALIFIED_PENSION
    if (
        net_qbi > 0
        and estimate.omitted_business_inputs
        and exact.eval("us_form_8995_A22")
    ):
        # Part II uses the applicable percentage for a service business.
        # The taxable income cap and minimum deduction can mask a wage limit.
        maximum = min(
            exact.eval("us_form_8995_A3"),
            exact.eval("us_form_8995_L14_limit"),
        )
        if exact.eval("us_form_8995_L17_deduction") < maximum:
            yield return_notices.wage_limit_notice(
                list(estimate.omitted_business_inputs)
            )


def _records(exact, point, directions):
    v, estimate, _, net_qbi, result = point
    records = result.assumptions + estimate.records(v, net_qbi, result)
    checks = provisional.records(
        _year().coverage["provisional_items"], v, estimate, exact, directions
    )
    return tuple(
        sorted(
            (
                *records,
                *_material_notices(exact, point),
                *return_notices.gross_rate_notices(
                    k for k in directions if len(directions) == 1 or v.get(k)
                ),
                *checks,
            ),
            key=lambda a: a.id,
        )
    )


def _project(*args, **kwargs):
    """Return the federal estimate with the released ordered record schema."""
    exact, point = _point(*args, **kwargs)
    return point[-1].model_copy(update={"assumptions": _records(exact, point, {})})


project_2026 = public_errors()(_project)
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
    # At full taxability the next taxable dollar is also a gross dollar.
    # Zero gross with an omitted taxable amount is the same boundary.
    for gross in ("ira_distributions", "pensions"):
        taxable = "taxable_" + gross
        if _cents(taxable, v[taxable] or 0) == _cents(gross, v[gross]):
            axes[taxable].extend(axes[gross])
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


def _rate_point(args, kwargs, output, wrt=None):
    exact, point = _point(*args, **kwargs)
    v, estimate, prepared, _, _ = point
    loaded = _year()
    if not isinstance(output, str):
        raise ValueError("Expected a named output")
    if output == "federal_earned_income_credit" and estimate.eic is None:
        if key := estimate.missing_eic_fact(v):
            raise DevelopmentRefusalError(
                "Missing EIC fact", stage="rate", field=key, condition=key
            )
        raise DevelopmentRefusalError(
            "Unknown earnings",
            stage="rate",
            field="schedule_1_income",
            condition="unclassified_earnings",
        )
    if output == "federal_earned_income_credit" and prepared.eic_ineligible:
        nodes = []
    else:
        nodes = _outputs(loaded, prepared, output)
    _check_planning_fact(exact, prepared, v)
    axes = _projection_axes(v, estimate, output)
    if isinstance(wrt, str) and wrt in axes and axes[wrt] is None:
        missing = None
        if wrt == "w2_income":
            missing = estimate.missing_covered
        elif (
            wrt == "social_security_benefits" and not v["filer_claimable_as_dependent"]
        ):
            missing = "lived_with_spouse"
        if missing:
            raise DevelopmentRefusalError(
                "Missing rate input", stage="rate", field=missing, condition=missing
            )
    if not nodes:
        axes = {k: [] if seeds is not None else None for k, seeds in axes.items()}
    return exact, nodes, axes, point


def _warn_provisional():
    if _year().coverage["provisional_items"]:
        warnings.warn(
            "This 2026 rate relies on draft IRS instructions. Pass with_assumptions=True for the applicable draft sources and conventions.",
            ProvisionalRateWarning,
            stacklevel=5,
        )


@public_errors()
def projected_marginal_rate(
    *args, wrt="w2_income", output="total_tax", with_assumptions=False, **kwargs
):
    """One exact planning tangent from the scalar projection."""
    exact, nodes, axes, point = _rate_point(args, kwargs, output, wrt)
    if not isinstance(wrt, str) or wrt not in SCALAR.parameters:
        raise GraphDirectionalError(
            f"Unknown marginal rate input {wrt!r}",
            code="planning_rate_unavailable",
            stage="directional",
            field="wrt",
            identifier="wrt",
        )
    if axes.get(wrt) is None:
        raise DevelopmentRefusalError(
            "Unavailable projection direction",
            stage="rate",
            field=wrt if isinstance(wrt, str) else "wrt",
        )
    value = _rate(exact, nodes, wrt, axes[wrt])
    if with_assumptions:
        return MarginalRateResult(
            rate=value, assumptions=_records(exact, point, {wrt: axes[wrt]})
        )
    _warn_provisional()
    return value


@public_errors()
def projected_marginal_rates(
    *args, output="total_tax", with_assumptions=False, **kwargs
):
    """One shared admitted point. None identifies an unavailable direction."""
    exact, nodes, axes, point = _rate_point(args, kwargs, output)
    rates = _all_rates(exact, nodes, axes)
    if with_assumptions:
        directions = {
            name: axes[name] for name, value in rates.items() if value is not None
        }
        return MarginalRatesResult(
            rates=rates, assumptions=_records(exact, point, directions)
        )
    _warn_provisional()
    return rates


def scalar_arguments(row, supplied):
    """Preserve raw pennies and omission of the service-business answer."""
    args = {name: row[name] for name in SCALAR.parameters if name in row}
    for name in ("qbi_is_sstb", "qbi_ubia", "qbi_w2_wages"):
        if supplied is not None and name not in supplied:
            args.pop(name, None)
    args["year"] = 2026
    return args


def projected_rows(indexed_rows, supplied):
    """Run each 2026 row once in caller order, keeping only its first refusal."""
    results = {}
    refusals = []
    first = None
    for index, row in indexed_rows:
        try:
            with public_errors(index):
                results[index] = _project(**scalar_arguments(row, supplied))
        except UnsupportedReturnError as error:
            error.details["row_index"] = index
            if error.code not in (MISSING, PENDING, OUTSIDE):
                if error.code is None:
                    error.code = "unsupported_input"
                error.args = (f"Row {index}: {error}",)
                raise
            if first is None:
                first = error
            refusals.append(
                dict(row_index=index, code=error.code, identifier=error.identifier)
            )
        except ValidationError as error:
            raise core._indexed_validation(error, index) from error
        except ValueError as error:
            if hasattr(error, "stage"):
                raise
            error.args = (f"Row {index}: {error}",)
            error.code = "invalid_input"
            error.details = {"row_index": index}
            raise
    if first is not None:
        first.details["refusals"] = refusals
        raise first
    return results


@public_errors()
def federal_batch(state, inputs, statuses, mode, facts, supplied, indices):
    """Evaluate materialized federal rows in graph-backend order."""
    if mode != "zip" or any(len(values) != len(statuses) for values in inputs.values()):
        raise ValueError("Expected one value per 2026 zip row")
    if facts is not None and (len(facts) != len(statuses) or any(facts)):
        _refuse("state_facts", "cannot apply state-specific facts on these 2026 routes")
    if bad := set(inputs) - (
        set(TaxReturnInput.model_fields) - {"year", "state", "filing_status"}
    ):
        _refuse(sorted(bad)[0], "is not a federal 2026 input")
    rows = [
        dict(
            {name: values[i] for name, values in inputs.items()},
            filing_status=status,
            state=state,
        )
        for i, status in enumerate(statuses)
    ]
    indices = range(len(rows)) if indices is None else indices
    results = projected_rows(zip(indices, rows, strict=True), supplied).values()
    return {name: [getattr(r, name) for r in results] for name in core._OUTPUT_COLUMNS}
