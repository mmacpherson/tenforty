"""Graph-based tax computation backend with autodiff and solver support."""

from __future__ import annotations

import functools
import itertools
import json
import logging
import math
import pathlib
import struct
import sys
from collections.abc import Callable, Iterable, Mapping, Sequence
from fractions import Fraction
from functools import lru_cache

from .. import state_facts as _facts
from ..errors import (
    GraphDirectionalError,
    GraphInputError,
    GraphResourceError,
    GraphSolverError,
)
from ..form_manifest import (
    by_jurisdiction,
    concept_fields,
    jurisdiction_form,
    limitation_reasons,
    manifest_for,
    require_writable_node,
    verify_graph_artifact,
)
from ..mappings import (
    DERIVED_NATURAL_SOURCES,
    FILING_STATUS_MAP,
    LINE_TO_NATURAL,
    NATURAL_TO_NODE,
    NATURAL_TO_NODES,
    STATE_FORM_NAMES,
    derived_chain_factor,
    federal_nodes_for,
    state_natural_to_node,
    state_output_lines,
)
from ..models import (
    DEDUCTION_CHOICE_ENCODING,
    NATURAL_FORM_CONFIG,
    OTS_INPUT_CARRIERS,
    SE_OWNER_INPUTS,
    SE_OWNER_WAGE_INPUTS,
    SPECIAL_RATE_GAIN_INPUTS,
    STATE_TO_FORM,
    FederalItemized,
    InterpretedTaxReturn,
    OTSDeductionType,
    OTSFilingStatus,
    OTSState,
    SolveResult,
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
    qbi_threshold,
    require_business_type,
    require_modeled_special_rate_gains,
    with_fields_set,
)
from ..routing import GRAPH_YEARS, select_backend

_STATE_PREFIXES = tuple(f"{name}_" for name in STATE_FORM_NAMES.values())
_ALL_KNOWN_PREFIXES = ("us_", *_STATE_PREFIXES)

logger = logging.getLogger(__name__)

_MODEL_CONTEXT_FIELDS = {"year", "state", "filing_status"}
# Inputs that reach the graph only through naturals derived from them:
# num_ctc_dependents is carried by the two Schedule 8812 counts, and
# num_eitc_children and eitc_eligible by the Schedule EIC count and eligibility.
_CARRIED_BY_DERIVED_FIELDS = {
    "num_ctc_dependents",
    "num_eitc_children",
    "eitc_eligible",
    # The filer's per-spouse amounts reach the filer's Schedule SE through
    # schedule_se_filer_profit and schedule_se_ss_wages.
    "filer_self_employment_income",
    "filer_social_security_wages",
}
# Per-spouse inputs written to the spouse's own Schedule SE; None (the pair not
# supplied) lowers to an unset node, which reads 0.
_OPTIONAL_SPOUSE_NATURALS = (
    "spouse_self_employment_income",
    "spouse_social_security_wages",
)
# Indicators of how other inputs were given, not amounts: a return whose forms
# do not read one loses nothing. schedule_se_split says each spouse's covered
# wages are known, which only Massachusetts Form 1 line 11 reads.
_INDICATOR_NATURALS = {"schedule_se_split"}
# Computed fields that exist only to fill an OTS form line the graph derives in
# its own spec from the same naturals: Massachusetts lines 11a and 20 come
# from the income naturals on both backends. Ohio's exemption count is likewise
# derived from the filing status and num_dependents, which the graph reads
# directly.
_OTS_ONLY_DERIVED_FIELDS = {
    "ma_contribution_deduction",
    "ma_interest_and_dividends",
    "oh_exemption_count",
    *OTS_INPUT_CARRIERS.values(),
}


def _natural_values(tax_input: TaxReturnInput) -> dict[str, object]:
    """Lower a validated public input model to graph-compatible natural values.

    federal_itemized lowers as two naturals: its regular-tax amount through the
    same nodes as the legacy itemized_deductions (Schedule A line 16, and for
    now each state line the legacy scalar reaches), and the AMT difference,
    regular_tax - amt, which Form 6251 adds to AMTI only when the return
    itemizes. The legacy scalar has no difference: graph allows it all for the
    AMT, its shipped convention.
    """
    values = tax_input.model_dump(
        exclude=_MODEL_CONTEXT_FIELDS
        | _CARRIED_BY_DERIVED_FIELDS
        | _OTS_ONLY_DERIVED_FIELDS
        | {"federal_itemized"}
    )
    values["qbi_is_sstb"] = bool(tax_input.qbi_is_sstb)
    values["standard_or_itemized"] = DEDUCTION_CHOICE_ENCODING[
        tax_input.standard_or_itemized
    ]
    for name in (*_OPTIONAL_SPOUSE_NATURALS, *_ABSENT_READS_AS_ZERO):
        if values.get(name) is None:
            values[name] = 0.0
    model = tax_input.federal_itemized
    values["itemized_amt_difference"] = 0.0
    if model is not None:
        values["itemized_deductions"] = model.regular_tax
        # The float runtime reads this float difference. The exact runtime
        # sets the node itself from the two amounts (_set_exact_differences).
        values["itemized_amt_difference"] = model.regular_tax - model.amt
    return values


_ABSENT_READS_AS_ZERO = (
    "taxable_ira_distributions",
    "taxable_pensions",
    "apart_last_six_months",
    "separation_agreement_or_decree",
    "separate_homes_at_year_end",
    "lived_with_spouse",
)
"""Optional inputs whose absence the graph reads as 0. The input model already
refuses an absent taxable amount beside a positive gross one, and
_require_retirement_facts an absent lived_with_spouse where it matters."""

SCHEDULE_R_CREDIT_NODE = "us_schedule_r_L22_elderly_disabled_credit"
_SCHEDULE_R_COLUMN = "__schedule_r_credit__"


def _lived_with_spouse_error(
    detail: str, row_index: int | None
) -> UnsupportedInputError:
    row = "" if row_index is None else f"Row {row_index}: "
    return UnsupportedInputError(
        f"{row}{detail} Pass lived_with_spouse=True if the filer lived with the "
        "spouse at any time during the year, or False if they lived apart all "
        "year. It has no default.",
        code="required_fact",
        identifier="lived_with_spouse",
        details={"row_index": row_index},
    )


def _require_retirement_facts(
    tax_input: TaxReturnInput, row_index: int | None = None
) -> None:
    """Require lived_with_spouse on a Married/Sep return with Social Security benefits."""
    if (
        tax_input.filing_status == OTSFilingStatus.MARRIED_SEPARATE
        and tax_input.social_security_benefits > 0
        and tax_input.lived_with_spouse is None
    ):
        raise _lived_with_spouse_error(
            "A Married/Sep return with social_security_benefits needs "
            "lived_with_spouse: the Social Security Benefits Worksheet's base "
            "amount is $25,000 if the filer lived apart from the spouse all year "
            "and $0 if they lived together at any time.",
            row_index,
        )


def _require_state_retirement_inputs(
    tax_input: TaxReturnInput, row_index: int | None = None
) -> None:
    """Refuse retirement income a graph state return would drop or count twice."""
    state = (
        tax_input.state.value
        if tax_input.state and tax_input.state != OTSState.NONE
        else None
    )
    inputs = tax_input.model_dump()
    if (
        state == "CA"
        and tax_input.social_security_benefits > 0
        and tax_input._state_facts.get("income_subtractions") is not None
        and not tax_input._state_facts.get(
            "income_subtractions_exclude_social_security"
        )
    ):
        prefix = "" if row_index is None else f"Row {row_index}: "
        raise UnsupportedInputError(
            f"{prefix}California subtracts federal line 6b automatically. Exclude Social Security "
            "from state_facts.CA.income_subtractions and pass income_subtractions_exclude_social_security=True.",
            code="required_fact",
            identifier="state_facts.CA.income_subtractions_exclude_social_security",
            details={"row_index": row_index},
        )
    reason = _facts.state_retirement_income_refusal(
        state, tax_input.year.value, inputs
    ) or _facts.va_social_security_conflict(state, inputs, tax_input._state_facts)
    if reason is None:
        return
    row = "" if row_index is None else f"Row {row_index}: "
    raise UnsupportedInputError(f"{row}{reason}", details={"row_index": row_index})


def _schedule_r_needs_lived_with_spouse(tax_input: TaxReturnInput) -> bool:
    """Whether the computed credit for the elderly assumed a lived-apart filer."""
    return (
        tax_input.filing_status == OTSFilingStatus.MARRIED_SEPARATE
        and tax_input.filer_65_or_older
        and tax_input.lived_with_spouse is None
    )


def _require_schedule_r_fact(
    tax_input: TaxReturnInput, credit: float, row_index: int | None = None
) -> None:
    """Refuse a Married/Sep 65+ return whose credit depends on lived_with_spouse."""
    if credit > 0 and _schedule_r_needs_lived_with_spouse(tax_input):
        raise _lived_with_spouse_error(
            "A Married/Sep return with filer_65_or_older has a credit for the "
            f"elderly (Schedule R) of {credit:.2f} if the filer lived apart from "
            "the spouse all year and none if they lived together at any time, "
            "so it needs lived_with_spouse.",
            row_index,
        )


SCHEDULE_R_TENTATIVE_NODE = "us_schedule_r_L20_tentative_credit"


def _require_schedule_r_planning_fact(tax_input: TaxReturnInput, evaluator) -> None:
    """Refuse a marginal rate whose Schedule R slope depends on lived_with_spouse.

    The credit can be 0 at the return only because the tax limit (line 21) is
    0; its slope still follows line 20, so a positive line 20 is enough.
    """
    if not _schedule_r_needs_lived_with_spouse(tax_input):
        return
    tentative = evaluator.eval(SCHEDULE_R_TENTATIVE_NODE)
    if tentative > 0:
        raise _lived_with_spouse_error(
            "A Married/Sep return with filer_65_or_older has a tentative credit "
            f"for the elderly (Schedule R line 20) of {tentative:.2f} if the filer "
            "lived apart from the spouse all year and none if they lived together "
            "at any time, so its marginal rates need lived_with_spouse.",
            None,
        )


_EXACT_DIFFERENCES = {"itemized_amt_difference"}
"""Naturals that are a difference of two amounts: the exact runtime reads
them as the difference of the two canonical decimals, in Rust."""


def _difference_operands(
    tax_input: TaxReturnInput, natural: str
) -> tuple[float, float]:
    model = tax_input.federal_itemized
    if natural != "itemized_amt_difference":
        raise KeyError(natural)
    return (0.0, 0.0) if model is None else (model.regular_tax, model.amt)


_INCOME_TAX_STATES_WITHOUT_GRAPH_CONFIG = {
    s
    for s, form_id in STATE_TO_FORM.items()
    if form_id is not None and s not in STATE_FORM_NAMES
}
if _INCOME_TAX_STATES_WITHOUT_GRAPH_CONFIG:
    logger.debug(
        "States with income tax forms but no StateGraphConfig (will use OTS backend): %s",
        _INCOME_TAX_STATES_WITHOUT_GRAPH_CONFIG,
    )


FEDERAL_OUTPUT_NODES: dict[str, str] = {
    "us_1040_L11_agi": "federal_adjusted_gross_income",
    "us_1040_L15_taxable_income": "federal_taxable_income",
    "us_form_8995_L16_qbi_deduction": "federal_qbi_deduction",
    "us_1040_L24_total_tax": "federal_total_tax",
    "us_form_6251_L11_amt": "federal_amt",
    # Schedule 2 line 4: the combined self-employment tax of both spouses'
    # Schedules SE, which is the one Schedule SE's line 12 without a split.
    "us_schedule_2_L4_self_employment_tax": "federal_se_tax",
    "us_form_8960_L17_niit": "federal_niit",
    "us_form_8959_L18_total_additional_medicare": "federal_additional_medicare_tax",
    "us_form_8812_L14_ctc_odc": "federal_child_tax_credit",
    # Form 1040 line 27 imports it; the resolver inlines that alias away.
    "us_schedule_eic_EITC": "federal_earned_income_credit",
}
FEDERAL_BRACKET_RATE_NODE = "us_1040_L15BracketRate_ordinary_bracket_rate"
PRE_QBI_TAXABLE_INCOME_NODE = "us_1040_L15_pre_qbi"
NET_QBI_NODE = "us_form_8995_L5_total_qbi"
NET_QBI = "net_qbi"
"""Internal batch column: Form 8995's net QBI on a return split by spouse."""
_PRE_QBI = "__pre_qbi__"
USES_ITEMIZED_NODE = "us_1040_UsesItemized"
FEDERAL_ITEMIZES = "federal_itemizes"
REPORTED_LINES = "reported_lines"
_LINE_PREFIX = "__reported_line__"
"""Internal batch column: whether each row's Form 1040 used Schedule A."""
_FEDERAL_FIELD_TO_NODE = {field: node for node, field in FEDERAL_OUTPUT_NODES.items()}

_STATE_ZERO_FIELDS = (
    "state_adjusted_gross_income",
    "state_taxable_income",
    "state_total_tax",
)
_STATE_RATE_FIELDS = ("state_tax_bracket", "state_effective_tax_rate")


def _state_output_node(form_name: str, line_name: str) -> str:
    """Resolve a state output line to a graph node name.

    A line that is already a fully-qualified node (e.g. "us_1040_L11_agi", which
    CT/NE/NM/OR reuse for state AGI) is used as-is; a bare line (e.g.
    "L17_ca_agi") is prefixed with the state form. Single- and batch-eval must
    resolve these identically, or the batch silently zero-fills a mis-prefixed
    node.
    """
    if "_" in line_name and not line_name.startswith("L"):
        return line_name
    return f"{form_name}_{line_name}"


def _lowered_input_nodes(
    natural_name: str, state: OTSState | None, year: int
) -> list[str]:
    """Every graph input node one natural input is written to, in one tax year.

    Scalar and batch evaluation both lower through this, so a natural reaches the
    same nodes, and is unsupported in the same cases, on either path.
    """
    nodes = federal_nodes_for(natural_name, year)
    state_node = state_natural_to_node(state, year).get(natural_name)
    if state_node:
        nodes.append(state_node)
    return nodes


# Naturals that federal law reads as well as some states. A nonzero value is
# supported only when the federal graph reads it too: a state node alone would
# let the federal return silently ignore it (num_dependents once dropped the
# child tax credit for CA and WI, tenforty-aqx.4.1.6). num_dependents reaches
# Schedule 8812 through the counts derived from it (DERIVED_NATURAL_SOURCES).
_FEDERAL_LAW_NATURALS = frozenset({"num_dependents"})


def _federal_carriers(natural_name: str) -> list[str]:
    """List the natural itself, or the derived naturals that carry it to the graph."""
    if natural_name in NATURAL_TO_NODES:
        return [natural_name]
    return [
        derived for derived, source in DERIVED_NATURAL_SOURCES if source == natural_name
    ]


def _reads_nonzero(natural_name: str, node_names: list[str]) -> bool:
    """Whether every return that legally reads this natural is given its value."""
    if natural_name in _FEDERAL_LAW_NATURALS:
        carriers = _federal_carriers(natural_name)
        return bool(carriers) and all(c in NATURAL_TO_NODES for c in carriers)
    return bool(node_names)


@lru_cache(maxsize=4)
def _graph_input_names(year: int) -> frozenset[str]:
    return frozenset(_load_resolved_graph(year).input_names())


def _require_input_nodes(
    natural_name: str, node_names: list[str], state: OTSState | None, year: int
) -> None:
    """Reject a mapping that names a node absent from the year's graph.

    A mapped node is required whatever the value: a zero that has nowhere to go
    is the same mapping defect as a nonzero one, and checking only nonzero
    values is what let scalar evaluation pass a mapping batch evaluation
    rejected.
    """
    missing = [n for n in node_names if n not in _graph_input_names(year)]
    if missing:
        raise RuntimeError(
            "Graph backend mapping error: expected input node not found.\n"
            f"Year: {year}\n"
            f"State: {state.value if state else None}\n"
            f"Natural field: {natural_name}\n"
            f"Expected node: {', '.join(missing)}"
        )


def _ots_maps_inputs(names: list[str], state: OTSState | None, year: int) -> bool:
    """Whether OTS computes this year's return for the state and reads every input."""
    forms = ["US_1040"]
    state_form = STATE_TO_FORM.get(state) if state is not None else None
    if state_form is not None:
        forms.append(state_form)
    configs = [NATURAL_FORM_CONFIG.get((year, form)) for form in forms]
    if any(config is None for config in configs):
        return False
    return all(
        any(
            name in config.input_map or OTS_INPUT_CARRIERS.get(name) in config.input_map
            for config in configs
        )
        for name in names
    )


def _form_for(state: OTSState | None, year: int) -> dict | None:
    return jurisdiction_form(year, state.value if state else None)


def _line_conventions(state: OTSState | None, year: int) -> tuple[dict, ...]:
    """Return the state form's line-conditional assumptions."""
    form = _form_for(state, year)
    return tuple(form.get("line_conventions", ())) if form else ()


@lru_cache(maxsize=256)
def _declared_rejection(state: OTSState | None, year: int, name: str) -> dict | None:
    form = _form_for(state, year)
    if form is None:
        return None
    concepts = concept_fields(year)
    return next(
        (
            rule
            for rule in form["rejections"]
            if rule["predicate"] == "nonzero"
            and any(name in concepts[concept] for concept in rule["concepts"])
        ),
        None,
    )


def _raise_unsupported(
    unsupported: list[tuple[str, object]], state: OTSState | None, year: int
) -> None:
    if not unsupported:
        return
    details = "\n".join(f"- {k}={v!r}" for k, v in unsupported)
    for name, _ in unsupported:
        rejection = _declared_rejection(state, year, name)
        if rejection is not None:
            raise UnsupportedInputError(
                f"{rejection['message']}\nUnsupported inputs:\n{details}",
                code="rejected_concept",
                identifier=rejection["id"],
                details=dict(unsupported),
            )
    if _ots_maps_inputs([name for name, _ in unsupported], state, year):
        remedy = "Provide these as 0 for now, or use backend='ots'."
    else:
        remedy = (
            "Provide these as 0; the OTS backend does not compute them for this "
            "return either."
        )
    raise UnsupportedInputError(
        "Graph backend does not yet support some non-zero inputs.\n"
        f"{remedy}\n"
        f"Unsupported inputs:\n{details}"
    )


def unsupported_inputs(
    tax_inputs: Iterable[TaxReturnInput],
) -> list[tuple[OTSState, int, str, object]]:
    """Find every nonzero input the graph cannot apply to its return.

    Returns ``(state, year, natural_name, first_nonzero_value)`` for each
    refused natural, per year and state. Scalar and batch evaluation, and the
    whole-batch preflight in ``evaluate_returns``, all decide support here.
    """
    reads: dict[tuple[OTSState, int, str], bool] = {}
    found: dict[tuple[OTSState, int, str], object] = {}
    for tax_input in tax_inputs:
        state, year = tax_input.state, tax_input.year.value
        for natural_name, value in _natural_values(tax_input).items():
            key = (state, year, natural_name)
            if (
                key in found
                or value == 0
                or value is None
                or natural_name in _INDICATOR_NATURALS
            ):
                continue
            if key not in reads:
                reads[key] = _declared_rejection(
                    state, year, natural_name
                ) is None and _reads_nonzero(
                    natural_name, _lowered_input_nodes(natural_name, state, year)
                )
            if not reads[key]:
                found[key] = value
    return [(state, year, name, value) for (state, year, name), value in found.items()]


FactLowering = Callable[[TaxReturnInput, object], dict[str, float]]


FACT_LOWERINGS: dict[tuple[str, str], FactLowering] = {}
"""How each state fact reaches the graph, keyed by (state, field name).

A lowering receives the validated return and the supplied value (only when the
field is active on that return, under tenforty.state_facts' projection rule)
and returns raw graph input node values to set. A fact the graph honours but
that has no lowering here is refused, never ignored."""

FACT_LOWERING_VALUES: dict[tuple[str, str], frozenset[object]] = {}
"""Lowerings that compute only some values; any other value is refused before
evaluation. A lowering absent here computes every valid value."""

FACT_LOWERING_PENDING: dict[tuple[str, str], str] = {}
"""The work that will compute the values a restricted lowering refuses."""


def _fact_node_values(tax_input: TaxReturnInput) -> dict[str, float]:
    form = _form_for(tax_input.state, tax_input.year.value)
    supplied = tax_input._state_facts
    values = {}
    if form is None:
        for name, value in supplied.items():
            for node, node_value in FACT_LOWERINGS[(tax_input.state.value, name)](
                tax_input, value
            ).items():
                if node in values:
                    raise RuntimeError(f"Two state facts set graph input {node!r}")
                values[node] = float(node_value)
        return values
    for fact in form["facts"]:
        if fact["kind"] != "state":
            continue
        status = tax_input.filing_status.value
        policy = next(
            (policy for policy in fact["policies"] if policy["status"] == status), None
        )
        if policy is None:
            continue
        value = supplied.get(fact["field"])
        if value is None:
            continue
        node = fact["node"]
        require_writable_node(form, node, value, validate_discrete=True)
        values[node] = float(value)
        if "presence_node" in fact:
            values[fact["presence_node"]] = 1.0
    return values


STATES_READING_FEDERAL_EIC = frozenset({OTSState.MO})
"""States whose graph return reads the federal earned income credit (Form 1040
line 27). Their tax depends on it, so they need the facts that determine it."""

STATES_REPORTING_UNDETERMINED_EIC = frozenset({OTSState.OH, OTSState.VA})
"""States whose graph return reads the federal earned income credit only for an
optional credit: an undetermined credit counts as 0 and the form reports that
assumption where it can matter (Virginia Schedule ADJ lines 14-16b, the Ohio
earned income credit on Schedule of Credits line 13). Derivatives
still refuse an undetermined credit; a solve counts it as 0 and refuses only
if the output at its answer depends on the facts."""


_HOUSEHOLD_SUMS = frozenset({"self_employment_income"})
"""Derived naturals that are a household total of per-spouse inputs. Every
reader of the total, state returns included, moves with either spouse's amount."""


_BENEFIT_AXES = {
    "az_140_L25_sub_ss_benefits": "Social Security",
    "il_1040_L5_retirement_subtraction": "Social Security and other retirement income",
    "me_1040me_L10_me_sub_social_security": "Social Security and railroad retirement benefits",
    "or_40_L15_or_sub_socsec": "Social Security",
    "va_760_L5_social_security": "Social Security and Tier 1 railroad retirement benefits",
}


def _require_owner_axis(tax_input: TaxReturnInput, var: str) -> None:
    """Vary self-employment income the way the return states it.

    A return split by owner changes one spouse's business at a time; a return
    without the split has only the household total.
    """
    if tax_input.splits_self_employment and var == "self_employment_income":
        message = (
            "This return splits self-employment income by spouse: vary "
            "filer_self_employment_income or spouse_self_employment_income, not "
            "self_employment_income."
        )
    elif not tax_input.splits_self_employment and var in SE_OWNER_INPUTS:
        message = (
            f"{var} applies only to a Married/Joint return that passes "
            "filer_self_employment_income and spouse_self_employment_income."
        )
    else:
        return
    raise UnsupportedInputError(
        message, code="invalid_axis", identifier=var, details={"input": var}
    )


def _require_self_employment_split(
    tax_input: TaxReturnInput, row_index: int | None = None
) -> None:
    """Refuse a split whose covered wages could matter but were not given.

    Rule: with the pair supplied and any W-2 wages on the return (w2_income
    nonzero), both filer_social_security_wages and spouse_social_security_wages
    are required, zero allowed. Household box 1 cannot say whose wages they are
    or how much of them is box 3, so neither owner's line 8a is inferred.
    """
    if not tax_input.splits_self_employment or not tax_input.w2_income:
        return
    missing = [
        name for name in SE_OWNER_WAGE_INPUTS if getattr(tax_input, name) is None
    ]
    if not missing:
        return
    row = "" if row_index is None else f"Row {row_index}: "
    raise UnsupportedInputError(
        f"{row}This joint return splits self-employment income by spouse and has "
        f"w2_income={tax_input.w2_income!r}, so each spouse's own Social Security "
        "wages (W-2 box 3 plus box 7) set how much of their wage base is left for "
        "self-employment earnings (Schedule SE line 8a). tenforty does not infer "
        f"them from w2_income. Pass {' and '.join(missing)}, zero allowed.",
        code="required_fact",
        identifier=missing[0],
        details={"missing": missing, "row_index": row_index},
    )


def require_form_8995(
    tax_input: TaxReturnInput,
    pre_qbi_taxable_income: float,
    net_qbi: float,
    row_index: int | None,
) -> None:
    """Require the service-business answer above the limit and refuse two businesses there.

    Over the joint threshold Form 8995-A figures each business's deduction
    from that business's own W-2 wages, UBIA and SSTB status. The public QBI
    inputs describe one business or a valid aggregation, so a return whose
    spouses each have a business is refused there. Exactly at the threshold
    Form 8995 still applies.
    """
    filer = tax_input.filer_self_employment_income
    spouse = tax_input.spouse_self_employment_income
    if not filer or not spouse:
        if tax_input.qbi_is_sstb is None:
            require_business_type(
                tax_input.year.value,
                tax_input.filing_status,
                pre_qbi_taxable_income,
                net_qbi,
                row_index,
            )
        return
    threshold = qbi_threshold(tax_input.year.value, tax_input.filing_status)
    if pre_qbi_taxable_income <= threshold:
        return
    row = "" if row_index is None else f"Row {row_index}: "
    raise UnsupportedInputError(
        f"{row}This {tax_input.year.value} joint return has two businesses, one "
        f"for each spouse (filer_self_employment_income={filer!r}, "
        f"spouse_self_employment_income={spouse!r}), and taxable income before "
        f"the qualified business income deduction of {pre_qbi_taxable_income:,.2f}, "
        f"over the ${threshold:,} Form 8995 limit for Married/Joint. Form 8995-A "
        "then figures each business's deduction from its own W-2 wages, UBIA and "
        "SSTB status, which qbi_w2_wages, qbi_ubia and qbi_is_sstb describe for one "
        "business only. tenforty does not compute this return.",
        code="unsupported_input",
        identifier="federal.form_8995a.two_businesses",
        details={"row_index": row_index, "threshold": threshold},
    )


def _possible_eic(evaluator, tax_input: TaxReturnInput, counts) -> float:
    # Schedule EIC computes the columns before applying Pub 596 Rule 6.
    limit = {2024: 11_600, 2025: 11_950}[tax_input.year.value]
    if evaluator.eval("us_schedule_eic_INVESTMENT_INCOME") > limit:
        return 0
    return max(evaluator.eval(f"us_schedule_eic_C{min(n, 3)}") for n in counts)


def _separate_credit_known_zero(tax_input: TaxReturnInput) -> bool:
    """Check for zero outside all possible positive columns."""
    if tax_input.separate_eic_route is None or tax_input.eitc_determined:
        return False
    evaluator, _ = _input_runtime(tax_input)
    children = tax_input.num_eitc_children
    return not _possible_eic(
        evaluator, tax_input, (children,) if children is not None else (1, 2, 3)
    )


def _require_eic_facts(tax_input: TaxReturnInput) -> None:
    if (
        tax_input.state not in STATES_READING_FEDERAL_EIC
        or tax_input.eitc_determined
        or _separate_credit_known_zero(tax_input)
    ):
        return
    missing = tax_input.missing_eic_fact
    raise UnsupportedInputError(
        f"{tax_input.state.value} graph returns subtract the federal earned "
        f"income credit, which needs {missing}: pass eitc_eligible=False if the "
        "filer cannot claim it, or eitc_eligible=True with num_eitc_children "
        "(EIC qualifying children, not dependents) and applicable separation facts.",
        code="required_fact",
        identifier=missing,
    )


def _require_declared_state_contract(
    tax_input: TaxReturnInput, row_index: int | None
) -> None:
    year = tax_input.year.value
    form = _form_for(tax_input.state, year)
    if form is None:
        return
    for refusal in form.get("unavailable_statuses", ()):
        if refusal["status"] == tax_input.filing_status.value:
            raise UnsupportedReturnError(
                refusal["message"],
                code="unavailable_status",
                identifier=refusal["id"],
            )
    for fact in form["facts"]:
        conditions = fact.get("required_when", ())
        constrained = fact.get("nonnegative_public_amount", False)
        if not conditions and not constrained:
            continue
        path = f"state_facts.{form['jurisdiction']}.{fact['field']}"
        value = tax_input._state_facts.get(fact["field"])
        row = "" if row_index is None else f"Row {row_index}: "
        if value is not None:
            if constrained and (
                isinstance(value, bool)
                or not isinstance(value, (int, float))
                or not 0 <= value <= sys.float_info.max
            ):
                raise UnsupportedInputError(
                    f"{row}{path} must be a finite nonnegative amount.",
                    code="fact_value_domain",
                    identifier=path,
                    details={"row_index": row_index},
                )
            continue
        for condition, field in _required_input_fields(tax_input, conditions):
            value = getattr(tax_input, field)
            if isinstance(value, FederalItemized):
                value = value.regular_tax or value.amt
            if value:
                raise _required_fact_error(
                    form["jurisdiction"], fact["field"], condition, field, row_index
                )


def _required_fact_error(
    state: str, fact: str, condition: dict, field: str, row_index: int | None
) -> UnsupportedInputError:
    row = "" if row_index is None else f"Row {row_index}: "
    return UnsupportedInputError(
        f"{row}{condition['description']} " + _pass_fact(state, fact),
        code="required_fact",
        identifier=f"state_facts.{state}.{fact}",
        details={"criterion": condition["id"], "input": field, "row_index": row_index},
    )


def _required_input_fields(
    tax_input: TaxReturnInput, conditions: Iterable[dict]
) -> Iterable[tuple[dict, str]]:
    """Yield direct nonzero-input triggers, respecting the deduction election."""
    for condition in conditions:
        if (
            condition["unless_standard"]
            and tax_input.standard_or_itemized == OTSDeductionType.STANDARD
        ):
            continue
        for concept in condition["concepts"]:
            yield condition, concept_fields(tax_input.year.value)[concept][0]


def _special_gain_axes_with_loss(tax_input: TaxReturnInput) -> set[str]:
    """Identify inputs whose increase requires short-term loss netting."""
    if tax_input.short_term_capital_gains >= 0:
        return set()
    return {
        node
        for field in SPECIAL_RATE_GAIN_INPUTS
        for node in _lowered_input_nodes(field, tax_input.state, tax_input.year.value)
    }


def _missing_marginal_facts(
    tax_input: TaxReturnInput, output_nodes: list[str]
) -> Iterable[tuple[list[str], str, dict, str]]:
    """Yield axes whose positive side requires an unanswered state question."""
    year = tax_input.year.value
    form = _form_for(tax_input.state, year)
    if not form or not any(
        node.startswith(f"{form['form']}_") for node in output_nodes
    ):
        return
    for fact in form["facts"]:
        if not fact.get("required_when"):
            continue
        name = fact["field"]
        if tax_input._state_facts.get(name) is not None:
            continue
        for condition, field in _required_input_fields(
            tax_input, fact.get("required_when", ())
        ):
            if getattr(tax_input, field) == 0:
                yield (
                    _lowered_input_nodes(field, tax_input.state, year),
                    name,
                    condition,
                    field,
                )


def _pass_fact(jurisdiction: str, field: str) -> str:
    """Say how to pass a required fact, in the form a caller writes it."""
    return (
        f"Pass state_facts=tenforty.state_facts.{jurisdiction}({field}=...), "
        "including an explicit zero if applicable."
    )


def _require_supported_inputs_before_invariants(
    tax_inputs: Iterable[TaxReturnInput], *, row_indices: Iterable[int] | None = None
) -> tuple[TaxReturnInput, ...]:
    """Run shared preflight phases before the runtime invariant checker."""
    returns = tuple(tax_inputs)
    indices = (None,) * len(returns) if row_indices is None else row_indices
    for tax_input, row_index in zip(returns, indices, strict=True):
        require_modeled_special_rate_gains(tax_input)
        _require_eic_facts(tax_input)
        _require_self_employment_split(tax_input, row_index)
        _require_retirement_facts(tax_input, row_index)
        _require_state_retirement_inputs(tax_input, row_index)
        _facts.require_facts_for(
            _facts.fact_row(
                tax_input.year, tax_input.state, tax_input.filing_status, "graph"
            ),
            tax_input._state_facts,
        )
        _require_declared_state_contract(tax_input, row_index)
    by_return: dict[tuple[OTSState, int], list[tuple[str, object]]] = {}
    for state, year, name, value in unsupported_inputs(returns):
        by_return.setdefault((state, year), []).append((name, value))
    for (state, year), unsupported in by_return.items():
        _raise_unsupported(unsupported, state, year)
    return returns


def require_supported_inputs(
    tax_inputs: Iterable[TaxReturnInput], *, row_indices: Iterable[int] | None = None
) -> None:
    """Refuse unsupported natural returns and nonzero inputs the graph cannot read."""
    for tax_input in _require_supported_inputs_before_invariants(
        tax_inputs, row_indices=row_indices
    ):
        _require_declared_invariants(tax_input)


def _require_line_conditional_facts(tax_input: TaxReturnInput, form: dict) -> None:
    """Refuse an absent state fact whose declared condition line is 1.

    The condition is a computed line (the spouse's income can decide a credit
    only when the filer's own income is low), so it is read from a runtime
    holding the return's inputs.
    """
    status = tax_input.filing_status.value
    pending = [
        (fact, condition)
        for fact in form["facts"]
        for condition in fact.get("required_when", ())
        if "line" in condition
        and status in condition["statuses"]
        and tax_input._state_facts.get(fact["field"]) is None
    ]
    if not pending:
        return
    evaluator, _ = _input_runtime(tax_input)
    for fact, condition in pending:
        if evaluator.eval(condition["line"]) >= 0.5:
            path = f"state_facts.{form['jurisdiction']}.{fact['field']}"
            raise UnsupportedInputError(
                f"{condition['description']} "
                + _pass_fact(form["jurisdiction"], fact["field"]),
                code="required_fact",
                identifier=path,
                details={"criterion": condition["id"], "status": status},
            )


def _require_planning_facts(
    tax_input: TaxReturnInput,
    output_nodes: list[str],
    overrides: Mapping[str, float] | None = None,
) -> None:
    """Refuse a derivative or solve whose output depends on an absent fact here.

    A fact's ``planning_required_when`` applies when the output reads one of
    the form's nodes other than its exempt (tax-only) outputs: such a figure
    can move with the fact even where tax does not, so plain evaluation
    reports the default it took, and planning asks for the fact. Checked at
    the point of a derivative and, through ``_require_planning_facts_at``, at
    every input a solve returns or reports. ``overrides`` sets raw graph
    inputs (a raw solve axis) on top of the return.
    """
    form = _form_for(tax_input.state, tax_input.year.value)
    if form is None:
        return
    prefix = f"{form['form']}_"
    status = tax_input.filing_status.value
    pending = [
        (fact, condition)
        for fact in form["facts"]
        for condition in fact.get("planning_required_when", ())
        if status in condition["statuses"]
        and tax_input._state_facts.get(fact["field"]) is None
        and any(
            node.startswith(prefix) and node not in condition["exempt_outputs"]
            for node in output_nodes
        )
    ]
    if not pending:
        return
    evaluator, _ = _input_runtime(tax_input)
    for node, value in (overrides or {}).items():
        evaluator.set(node, value)
    for fact, condition in pending:
        if evaluator.eval(condition["line"]) >= 0.5:
            path = f"state_facts.{form['jurisdiction']}.{fact['field']}"
            raise UnsupportedInputError(
                f"{condition['description']} "
                + _pass_fact(form["jurisdiction"], fact["field"]),
                code="required_fact",
                identifier=path,
                details={
                    "criterion": condition["id"],
                    "status": status,
                    "outputs": output_nodes,
                    **({"inputs": dict(overrides)} if overrides else {}),
                },
            )


def _require_planning_facts_at(
    tax_input: TaxReturnInput,
    output_nodes: list[str],
    var: str,
    input_nodes: list[str],
    values: Iterable[float],
    rebuild: Callable[[float], TaxReturnInput] | None = None,
) -> None:
    """Check the planning facts at every input a solve returns or reports.

    Called on a solve's answer on every path (exact, float, natural or raw
    axis) and on both ends of a ``bracket_exhausted`` failure, whose details
    state an output at an input. A natural axis is rebuilt as a validated
    return; a raw axis is set on the return's runtime. An input where the
    absent facts could move the output is refused with ``required_fact``.
    """
    if rebuild is None and var in TaxReturnInput.model_fields:
        rebuild = _validated_copy(tax_input, var)
    for value in values:
        if rebuild is not None:
            _require_planning_facts(rebuild(value), output_nodes)
        else:
            _require_planning_facts(
                tax_input, output_nodes, {node: value for node in input_nodes}
            )


def _require_declared_invariants(tax_input: TaxReturnInput) -> None:
    form = _form_for(tax_input.state, tax_input.year.value)
    if form is None:
        return
    _validate_declared_bound_facts(tax_input, form)
    _require_line_conditional_facts(tax_input, form)
    status = tax_input.filing_status.value
    ids = [rule["id"] for rule in form["invariants"] if status in rule["statuses"]]
    if not ids:
        return
    evaluator, _ = _input_runtime(tax_input)
    try:
        evaluator.check_invariants(ids)
    except ValueError as error:
        if getattr(error, "code", None) != "invariant_failed":
            raise
        rule = next(
            rule for rule in form["invariants"] if rule["id"] == error.identifier
        )
        raise UnsupportedInputError(
            rule["message"],
            code=error.code,
            identifier=error.identifier,
            details={
                key: int(value) if key in {"left", "right"} else value
                for key, value in error.details.items()
            },
        ) from error


def _validate_declared_bound_facts(tax_input: TaxReturnInput, form: dict) -> None:
    status = tax_input.filing_status.value
    concepts = concept_fields(tax_input.year.value)
    for fact in form["facts"]:
        if fact["kind"] != "bound" or not any(
            policy["status"] == status for policy in fact["policies"]
        ):
            continue
        value = getattr(tax_input, concepts[fact["concept"]][0])
        if value is not None:
            require_writable_node(form, fact["node"], value, validate_discrete=True)


def _require_declared_outputs(
    state: OTSState | None, year: int, status: str, outputs: Iterable[str]
) -> None:
    if not state:
        return
    form = _form_for(state, year)
    if form is None:
        return
    public_fields = {entry["node"]: entry["field"] for entry in form["outputs"]}
    for output in outputs:
        field = public_fields.get(output, output)
        reasons = limitation_reasons(year, state.value, status, "Python", field)
        if reasons:
            raise UnsupportedReturnError(
                f"{state.value} {field} is limited by {', '.join(reasons)}",
                code="limited_output",
                identifier=field,
                details={"reasons": reasons},
            )


def _require_declared_axes(year: int, inputs: list[str]) -> None:
    discrete = set()
    for form in by_jurisdiction(year).values():
        discrete.update(
            fact["node"] for fact in form["facts"] if fact["unit"] in {"Count", "Bool"}
        )
    if restricted := discrete.intersection(inputs):
        raise ValueError(
            f"Discrete graph inputs cannot be varied: {', '.join(sorted(restricted))}"
        )


def _require_declared_perturbation_ownership(
    tax_input: TaxReturnInput, outputs: list[str], inputs: list[str] | None
) -> None:
    year = tax_input.year.value
    form = _form_for(tax_input.state, year)
    if form is None or not any(node.startswith(f"{form['form']}_") for node in outputs):
        return
    concepts = concept_fields(year)
    for requirement in form["planning"]:
        if tax_input.filing_status.value not in requirement["statuses"]:
            continue
        naturals = {
            name for concept in requirement["concepts"] for name in concepts[concept]
        }
        naturals.update(
            derived for derived, source in DERIVED_NATURAL_SOURCES if source in naturals
        )
        owned_nodes = {
            node
            for name in naturals
            for node in _lowered_input_nodes(name, tax_input.state, year)
        }
        if inputs is None or owned_nodes.intersection(inputs):
            raise UnsupportedInputError(
                requirement["message"],
                code="planning_needs_owner",
                identifier=requirement["id"],
                details={"inputs": inputs, "outputs": outputs},
            )


def _require_prepared_amounts_fixed(
    tax_input: TaxReturnInput, inputs: list[str]
) -> None:
    """Refuse a derivative or solve axis that carries a prepared itemized amount.

    Checked on resolved input nodes, so a natural name, a bare node and a
    prefixed node are refused alike. The AMT-difference carrier is internal to
    federal_itemized and is never an axis. When federal_itemized is supplied,
    its regular-tax carriers (Schedule A line 16 and any state line it is
    forwarded to) are held fixed too; the legacy itemized_deductions axis
    stays available when it is the input in use.
    """
    year = tax_input.year.value
    carriers = set(
        _lowered_input_nodes("itemized_amt_difference", tax_input.state, year)
    )
    if tax_input.federal_itemized is not None:
        carriers |= set(
            _lowered_input_nodes("itemized_deductions", tax_input.state, year)
        )
    form = _form_for(tax_input.state, year)
    if form is not None:
        state_carriers = {
            fact["node"] for fact in form["facts"] if fact.get("required_when")
        }
        state_axes = sorted(state_carriers.intersection(inputs))
        if state_axes:
            raise ValueError(
                f"{', '.join(state_axes)} carries a prepared state amount, held fixed."
            )
    named = sorted(carriers.intersection(inputs))
    if named:
        raise ValueError(
            f"{', '.join(named)} carries a federal_itemized amount, which is "
            "unsupported as a derivative or solve axis: federal_itemized amounts "
            "are prepared amounts, held fixed."
        )


def _state_output_node_for_field(state: OTSState, field: str, year: int) -> str:
    """Resolve a public state output field to its selected state's graph node."""
    form_name = STATE_FORM_NAMES.get(state)
    if form_name is None:
        raise ValueError(f"Graph backend does not support state: {state.value}")

    line_name = state_output_lines(state, year).get(field)
    if line_name is None:
        raise ValueError(
            f"State {state.value} does not provide output field {field!r} for {year}"
        )
    return _state_output_node(form_name, line_name)


def _derived_requests(state: OTSState | None, year: int) -> list[tuple[str, dict]]:
    """List derived result fields as exact combinations of graph nodes.

    Each is computed on the exact values and converted to a float once:
    sums and differences of money, rates as percents, and effective rates as
    tax / taxable income x 100 (none unless taxable income is positive).
    """
    fed = _FEDERAL_FIELD_TO_NODE
    federal_total = fed["federal_total_tax"]
    requests = [
        (
            "federal_income_tax",
            {
                "linear": [
                    [federal_total, 1],
                    [fed["federal_se_tax"], -1],
                    [fed["federal_niit"], -1],
                    [fed["federal_additional_medicare_tax"], -1],
                ]
            },
        ),
        (
            "federal_effective_tax_rate",
            {
                "ratio_percent": {
                    "numerator": [[federal_total, 1]],
                    "denominator": [[fed["federal_taxable_income"], 1]],
                }
            },
        ),
        ("federal_tax_bracket", {"linear": [[FEDERAL_BRACKET_RATE_NODE, 100]]}),
    ]
    total = [[federal_total, 1]]
    if state and state != OTSState.NONE:
        form = STATE_FORM_NAMES[state]
        lines = {
            key: _state_output_node(form, line)
            for key, line in state_output_lines(state, year).items()
        }
        if "state_total_tax" in lines:
            total.append([lines["state_total_tax"], 1])
            if "state_taxable_income" in lines:
                requests.append(
                    (
                        "state_effective_tax_rate",
                        {
                            "ratio_percent": {
                                "numerator": [[lines["state_total_tax"], 1]],
                                "denominator": [[lines["state_taxable_income"], 1]],
                            }
                        },
                    )
                )
        if "state_tax_bracket" in lines:
            requests.append(
                ("state_tax_bracket", {"linear": [[lines["state_tax_bracket"], 100]]})
            )
    requests.append(("total_tax", {"linear": total}))
    return requests


def _forms_dir() -> pathlib.Path:
    """Get the forms directory path."""
    pkg_forms = pathlib.Path(__file__).parent.parent / "forms"
    if pkg_forms.exists():
        return pkg_forms
    return pathlib.Path(__file__).parent.parent.parent.parent / "forms"


@lru_cache(maxsize=4)
def _load_resolved_graph_snapshot(year: int):
    """Keep the verified graph text and evaluator together for the selected year.

    The Haskell compiler resolves every cross-form import at build time
    (tenforty-ovz), so there is nothing to link at runtime — just load and
    evaluate. Eval is demand-driven, so requesting one state's outputs only
    touches that state plus federal; the other states stay dormant.
    """
    from ..graphlib import Graph

    graph_json, _ = verify_graph_artifact(_forms_dir(), year)
    return Graph.from_json(graph_json), graph_json


def _load_resolved_graph(year: int):
    """Return the float graph used by the legacy solver."""
    graph, _ = _load_resolved_graph_snapshot(year)
    return graph


@lru_cache(maxsize=4)
def _load_exact_graph(year: int):
    """Return the exact graph, from the same verified snapshot, for evaluation."""
    from ..graphlib import graphlib as native

    _, graph_json = _load_resolved_graph_snapshot(year)
    return native._ExactGraph.from_json(graph_json)


def _input_runtime(tax_input: TaxReturnInput, *, exact: bool = True):
    """Populate a runtime from the normalized natural inputs and supplied facts.

    Values and planning rates use the exact runtime. The legacy solver
    requests the float runtime with ``exact=False``.
    """
    from ..graphlib import FilingStatus, Runtime
    from ..graphlib import graphlib as native

    require_modeled_special_rate_gains(tax_input)
    inputs_dict = _natural_values(tax_input)
    year = tax_input.year.value
    graph = _load_resolved_graph(year)
    filing_status = FilingStatus.from_str(
        FILING_STATUS_MAP.get(tax_input.filing_status, "single")
    )
    evaluator = (
        native._ExactRuntime(_load_exact_graph(year), filing_status)
        if exact
        else Runtime(graph, filing_status)
    )

    form = _form_for(tax_input.state, year)
    bound_facts = (
        {fact["node"]: fact for fact in form["facts"] if fact["kind"] == "bound"}
        if form
        else {}
    )
    for natural_name, value in inputs_dict.items():
        node_names = _lowered_input_nodes(natural_name, tax_input.state, year)
        _require_input_nodes(natural_name, node_names, tax_input.state, year)
        if value is None:
            continue
        for node_name in node_names:
            if fact := bound_facts.get(node_name):
                if not any(
                    policy["status"] == tax_input.filing_status.value
                    for policy in fact["policies"]
                ):
                    continue
            if value != 0 or (fact and natural_name in tax_input.model_fields_set):
                if exact and natural_name in _EXACT_DIFFERENCES:
                    evaluator.set_difference(
                        node_name, *_difference_operands(tax_input, natural_name)
                    )
                else:
                    evaluator.set(node_name, value)
    for node_name, value in _fact_node_values(tax_input).items():
        evaluator.set(node_name, value)

    return evaluator, graph


_OPERAND_KEYS = ("left", "right", "arg", "cond", "then", "otherwise", "income", "fact")


def nodes_depending_on(year: int, target: str) -> frozenset[str]:
    """Names of the resolved graph's nodes whose value depends on ``target``."""
    _, graph_json = _load_resolved_graph_snapshot(year)
    return _nodes_depending_on(graph_json, target)


@lru_cache(maxsize=8)
def _nodes_depending_on(graph_json: str, target: str) -> frozenset[str]:
    nodes = json.loads(graph_json)["nodes"]

    def operands(node_id: int) -> list[int]:
        op = nodes[str(node_id)]["op"]
        found = [op[key] for key in _OPERAND_KEYS if isinstance(op.get(key), int)]
        return found + list(op.get("values", {}).values())

    target_id = next(int(i) for i, node in nodes.items() if node.get("name") == target)
    depends: dict[int, bool] = {target_id: True}
    for start in map(int, nodes):
        stack = [(start, False)]
        while stack:
            current, expanded = stack.pop()
            if current in depends:
                continue
            if expanded:
                depends[current] = any(depends[o] for o in operands(current))
                continue
            stack.append((current, True))
            stack.extend((o, False) for o in operands(current) if o not in depends)
    return frozenset(
        nodes[str(i)].get("name", "") for i, flag in depends.items() if flag
    )


EIC_OUTPUT_NODE = _FEDERAL_FIELD_TO_NODE["federal_earned_income_credit"]


def _require_eic_determined_for(
    tax_input: TaxReturnInput, nodes: list[str], output: str
) -> None:
    """Refuse a derivative or solve whose output reads an undetermined EIC."""
    if tax_input.eitc_determined:
        return
    reading = nodes_depending_on(tax_input.year.value, EIC_OUTPUT_NODE)
    if any(node in reading for node in nodes):
        missing = tax_input.missing_eic_fact
        raise UnsupportedInputError(
            f"{output} depends on the federal earned income credit, "
            f"which is not determined without {missing}: pass "
            "eitc_eligible=False if the filer cannot claim it, or "
            "eitc_eligible=True with num_eitc_children. A derivative or solve "
            "never treats an undetermined credit as 0.",
            code="required_fact",
            identifier=missing,
        )


def _eic_left_open(tax_input: TaxReturnInput, nodes: list[str]) -> bool:
    """Whether a solve may run with the EIC undetermined, checking its answer.

    Only an Ohio or Virginia output whose only reading of the credit is the
    state's optional credit: evaluation counts an undetermined credit as 0
    there, and the solve then checks that its answer does not depend on it.
    """
    if tax_input.eitc_determined:
        return False
    if tax_input.state not in STATES_REPORTING_UNDETERMINED_EIC:
        return False
    reading = nodes_depending_on(tax_input.year.value, EIC_OUTPUT_NODE)
    readers = [node for node in nodes if node in reading]
    return bool(readers) and all(node.startswith(_STATE_PREFIXES) for node in readers)


def _with_eic_facts(
    candidate: TaxReturnInput, eligible: bool, children: int | None = None
) -> TaxReturnInput:
    """Copy a return with the EIC determined: not eligible, or with these children."""
    fields = {name: getattr(candidate, name) for name in candidate.model_fields_set}
    if eligible and candidate.separate_eic_route is not None:
        if candidate.apart_last_six_months is None:
            fields["apart_last_six_months"] = True
        elif candidate.apart_last_six_months is False:
            for name in (
                "separation_agreement_or_decree",
                "separate_homes_at_year_end",
            ):
                if fields.get(name) is None:
                    fields[name] = True
    determined = TaxReturnInput.model_validate(
        fields | {"eitc_eligible": eligible, "num_eitc_children": children}
    )
    determined.__pydantic_private__ = dict(candidate.__pydantic_private__ or {})
    return determined


def omitted_state_eic_possible(tax_input: TaxReturnInput, credit: float | None) -> bool:
    """Screen a disclosure without changing any filed amount or eligibility fact."""
    if tax_input.state == OTSState.IL and not credit:
        # Schedule IL-E/EITC Step 4. The federal bar may be age or an ITIN.
        route = tax_input.separate_eic_route
        if route in ("barred", "no_child") or tax_input.claimable_as_dependent:
            return False
        if tax_input.num_eitc_children is not None:
            counts = (tax_input.num_eitc_children,)
        elif tax_input.eitc_eligible is True:
            counts = range(int(route is not None), 4)
        elif tax_input.num_dependents:
            children = min(tax_input.num_dependents, 3)
            counts = (children,) if route is not None else (0, children)
        elif route is not None:
            return False
        else:
            counts = (0,)
        evaluator, _ = _input_runtime(tax_input)
        return bool(_possible_eic(evaluator, tax_input, counts))
    if credit is None:
        separate = tax_input.separate_eic_route is not None
        if tax_input.eitc_eligible is True:
            if tax_input.state == OTSState.ME:
                return False  # Maine already reports every affirmative answer.
            children = tax_input.num_eitc_children
            counts = (children,) if children is not None else range(int(separate), 4)
        elif tax_input.num_dependents or (separate and tax_input.num_eitc_children):
            count = tax_input.num_eitc_children
            counts = (min(tax_input.num_dependents if count is None else count, 3),)
        else:
            return False
        evaluator, _ = _input_runtime(tax_input)
        credit = _possible_eic(evaluator, tax_input, counts)
    elif tax_input.state in (OTSState.CA, OTSState.NY) and credit > 0:
        evaluator, _ = _input_runtime(tax_input)
    else:
        return credit > 0
    if credit <= 0:
        return False
    if tax_input.state == OTSState.NY:
        # IT-215 lines 12-16. Worksheet B has no resident or accumulation
        # distribution credits on this route. Round the tentative credit half up.
        offset = min(
            evaluator.eval("ny_it201_L39_ny_bracket_tax"),
            evaluator.eval("ny_it201_L40_household_credit"),
        )
        return (int(credit) * 3 + 5) // 10 > offset
    if tax_input.state == OTSState.CA:
        # FTB 3514 Steps 1-2. State-only wage adjustments and qualifying
        # children can differ, so screen only known disqualifying amounts.
        ceiling, investment = {2024: (31951, 4674), 2025: (32901, 4814)}[
            tax_input.year.value
        ]
        return (
            evaluator.eval("us_1040_L11_agi") < ceiling
            and evaluator.eval("us_schedule_eic_INVESTMENT_INCOME") <= investment
        )
    return True


STATE_PLANNING_DEFECT: str | None = None
"""While set to a tracking id, derivatives and solves of a state-dependent output are refused.

It held "tenforty-s48h.76" while whole-dollar rounding lowered to a zero-slope
floor, which read a zero state slope for IL, MS and OR (and ME, NC and OH).
Rounding now carries the identity planning tangent, so state planning is open.
The browser contract publishes the same switch as ``state_slopes``.
"""


def _require_federal_planning_output(
    tax_input: TaxReturnInput, output: str, output_nodes: list[str]
) -> None:
    """Refuse a derivative or solve whose output reads a state node."""
    if STATE_PLANNING_DEFECT is None:
        return
    state_nodes = [node for node in output_nodes if node.startswith(_STATE_PREFIXES)]
    if not state_nodes:
        return
    state = tax_input.state.value if tax_input.state else "state"
    raise UnsupportedReturnError(
        f"Derivatives and solves of {output!r} on the {state} "
        f"{tax_input.year.value} return are refused: it depends on the state "
        f"return ({', '.join(state_nodes)}), and graph state derivatives are "
        f"not reliable while {STATE_PLANNING_DEFECT} is open. Ask for a "
        "federal output, such as output='federal_total_tax', or compare "
        "evaluate_return results. allow_unvalidated does not lift this."
    )


def _require_validated(year: object, state: object, allow_unvalidated: bool) -> None:
    """Apply the public scope rule: refuse an unvalidated state unless opted in."""
    select_backend("graph", year, state, allow_unvalidated=allow_unvalidated)


PROPOSAL_ITERATIONS = 25
"""The float solver's Newton iteration cap when it only proposes a candidate
for the exact solve. A stall can add as many bisection midpoints inside the
float solver, so a proposal takes at most about twice this many residual
evaluations (plus gradients)."""

_SOLVE_DOMAIN_UPPER = float(2**50)
"""The exact solve's default upper search bound, in dollars."""


_UNSOLVABLE_OUTPUTS = frozenset(
    {"federal_effective_tax_rate", "state_effective_tax_rate", "federal_income_tax"}
)
"""Result fields that are no fixed multiple of a sum of lines, on any return."""


@lru_cache(maxsize=4)
def _graph_node_names(year: int) -> frozenset[str]:
    return frozenset(_load_resolved_graph(year).node_names())


def _require_known_input(
    tax_input: TaxReturnInput, var: str, input_nodes: list[str]
) -> None:
    """Refuse a solve axis that is no field of the return and no graph input."""
    if var in TaxReturnInput.model_fields:
        return
    known = _graph_node_names(tax_input.year.value)
    if input_nodes and all(node in known for node in input_nodes):
        return
    amounts = sorted(
        name
        for name, field in TaxReturnInput.model_fields.items()
        if field.annotation is float
    )
    raise GraphInputError(
        f"for_input {var!r} is not an input of this return. Pass a dollar field "
        f"({', '.join(amounts)}) or a graph input line name.",
        code="unknown_input",
        stage="prepare",
        details={"input": var},
    )


def _held_fact_refusal(
    tax_input: TaxReturnInput, var: str, error: GraphInputError
) -> UnsupportedInputError:
    """Explain a declared consistency rule that fails at a solve candidate.

    The return passed the rule at its own values (checked before the solve,
    with the rule's own message), so it is a candidate that breaks it: the
    state facts are held fixed while the input moves.
    """
    state = tax_input.state.value
    return UnsupportedInputError(
        f"The solve reached a value of {var} at which the {state} state facts "
        f"you supplied, which it holds fixed, no longer satisfy {state}'s "
        "consistency rule for them, so that return would be refused. No income "
        "is returned. To solve a federal-only output, pass state=None.",
        code="invariant_failed",
        identifier=error.identifier,
        details={"input": var},
    )


_SPECIAL_GAIN_PARTNER = {
    "collectibles_gain": "unrecaptured_section_1250_gain",
    "unrecaptured_section_1250_gain": "collectibles_gain",
}


def _exact(value: float) -> Fraction:
    """Read a float amount as the input model reads it: its shortest decimal."""
    return Fraction(str(value))


def _largest_within(bound: Fraction) -> float:
    """Return the largest float the model reads as no more than ``bound``."""
    value = float(bound)
    while _exact(value) > bound:
        value = math.nextafter(value, -math.inf)
    return value


def _smallest_within(bound: Fraction) -> float:
    """Return the smallest float the model reads as no less than ``bound``."""
    value = float(bound)
    while _exact(value) < bound:
        value = math.nextafter(value, math.inf)
    return value


def _solve_domain(
    tax_input: TaxReturnInput, var: str, seed: float
) -> tuple[float, float]:
    """Return the exact solve's search interval for ``var``: values the model accepts.

    Every amount axis is searched in [0, max(2**50, seed)]. The special-rate
    gains are parts of the long-term gain, so collectibles_gain and
    unrecaptured_section_1250_gain stop at the long-term gain less the other
    part (rounded inward, read as the model reads decimals), and at 0 when the
    short-term total is a loss, which the model refuses beside either part.
    long_term_capital_gains starts at their sum.
    """
    upper = max(_SOLVE_DOMAIN_UPPER, seed)
    if var in _SPECIAL_GAIN_PARTNER:
        if tax_input.short_term_capital_gains < 0:
            return (0.0, 0.0)
        room = _exact(tax_input.long_term_capital_gains) - _exact(
            getattr(tax_input, _SPECIAL_GAIN_PARTNER[var])
        )
        return (0.0, max(0.0, _largest_within(room)))
    if var == "long_term_capital_gains":
        special = _exact(tax_input.collectibles_gain) + _exact(
            tax_input.unrecaptured_section_1250_gain
        )
        if special > 0:
            return (_smallest_within(special), upper)
    return (0.0, upper)


def _require_float_solve_bounded(
    tax_input: TaxReturnInput, var: str, input_nodes: list[str]
) -> None:
    """Refuse a float-solver axis whose legal range the float solver cannot hold.

    The float solver has no domain: on a special-rate gain, or on a capital
    gain total beside a positive special-rate gain, it can answer with an
    amount the input model refuses.
    """
    special = tax_input.collectibles_gain > 0 or (
        tax_input.unrecaptured_section_1250_gain > 0
    )
    names = {*_SPECIAL_GAIN_PARTNER}
    if special:
        names |= {"long_term_capital_gains", "short_term_capital_gains"}
    nodes = {node for name in names for node in NATURAL_TO_NODES.get(name, ())}
    if var in names or nodes & set(input_nodes):
        raise GraphInputError(
            f"{var} cannot be solved for on this return: it uses the float "
            "solver (a line alias or graph node as the input, or a state outside "
            "graph scope), which cannot keep collectibles_gain and "
            "unrecaptured_section_1250_gain within long_term_capital_gains.",
            code="invalid_axis",
            stage="prepare",
            details={"input": var},
        )


def _float_solve_exception(tax_input: TaxReturnInput, var: str) -> bool:
    """Report whether the float solver serves this solve; all others are exact.

    A line alias or raw graph node as the axis, or a state with no manifest
    declaration (allow_unvalidated).
    """
    return var not in TaxReturnInput.model_fields or not _state_declared(tax_input)


def _state_declared(tax_input: TaxReturnInput) -> bool:
    """Whether the manifest declares the row's state, as a form or as no-tax.

    The exact preparation binds a state's carriers only from its manifest
    declarations. A state outside graph scope without them (reachable with
    allow_unvalidated) keeps the float solver.
    """
    if not tax_input.state or tax_input.state == OTSState.NONE:
        return True
    year = tax_input.year.value
    if _form_for(tax_input.state, year) is not None:
        return True
    prefix = f"{tax_input.state.value.lower()}_"
    manifest = manifest_for(year) or {}
    return any(
        entry["form"].startswith(prefix) and entry.get("no_individual_income_tax")
        for entry in manifest.get("inventory", ())
    )


def _validated_copy(
    tax_input: TaxReturnInput, var: str
) -> Callable[[float], TaxReturnInput]:
    """Rebuild a model with one amount changed, validated, keeping its facts."""

    def rebuild(value: float) -> TaxReturnInput:
        fields = {name: getattr(tax_input, name) for name in tax_input.model_fields_set}
        replay = TaxReturnInput.model_validate(fields | {var: value})
        replay.__pydantic_private__ = dict(tax_input.__pydantic_private__ or {})
        return replay

    return rebuild


def _detail_number(value: float) -> float | str:
    """Return a float error detail, as its decimal string beyond 2**53 - 1."""
    return value if abs(value) <= (1 << 53) - 1 else repr(value)


def _exact_amount(value: Fraction) -> str:
    """Write an exact amount in dollars and cents, or "about" when it has more.

    Formatted from the rational itself, so amounts that differ print
    differently even where their nearest floats coincide.
    """
    sign = "-" if value < 0 else ""
    cents = abs(value) * 100
    whole_cents = round(cents)
    text = f"{sign}{whole_cents // 100:,}.{whole_cents % 100:02d}"
    return text if whole_cents == cents else f"about {text}"


def _amount(value: float) -> str:
    """Write a float as dollars and cents when it has no finer digits, else in full."""
    if round(value, 2) == value:
        return f"{value:,.2f}"
    return format(value, ",")


_EIC_COUNTED_AS_ZERO = (
    " The probes counted the federal earned income credit as 0 where it was "
    "not determined (eitc_eligible unset, or True without num_eitc_children)."
)


def _solver_error_for(
    error: GraphSolverError,
    var: str,
    seed: float,
    domain: tuple[float, float],
    eic_open: bool = False,
) -> GraphSolverError:
    """Restate a native solver failure in terms of the public input."""
    note = _EIC_COUNTED_AS_ZERO if eic_open else ""
    if error.code == "no_bracket":
        message = (
            f"No probe of {var} outward from {seed!r}, within [{domain[0]!r}, "
            f"{domain[1]!r}], gave an output on the other side of the target. "
            "The probes are local evidence; they do not show the target is "
            f"unattainable.{note}"
        )
        details = dict(error.details) | {
            "input": var,
            "seed": _detail_number(seed),
            "domain": [_detail_number(bound) for bound in domain],
        }
    elif note:
        message, details = f"{error}{note}", dict(error.details)
    else:
        return error
    return GraphSolverError(
        message, code=error.code, stage=error.stage, details=details
    )


class _StepEnd:
    """One end of an exhausted bracket: an input and its exact output."""

    def __init__(self, endpoint: dict, target: Fraction, scale: int) -> None:
        self.value = struct.unpack(">d", bytes.fromhex(endpoint["bits"]))[0]
        native = Fraction(
            int(endpoint["residual"]["n"]), int(endpoint["residual"]["d"])
        )
        self.residual = scale * native
        self.output = target + self.residual


def _step_ends(
    error: GraphSolverError, target: Fraction, scale: int
) -> tuple[_StepEnd, _StepEnd]:
    """Return the two adjacent inputs of a bracket_exhausted failure, lower first."""
    lower, upper = sorted(
        (_StepEnd(endpoint, target, scale) for endpoint in error.details["endpoints"]),
        key=lambda end: end.value,
    )
    return lower, upper


def _closer_end(lower: _StepEnd, upper: _StepEnd) -> _StepEnd:
    """Return the end whose exact output is closer to the target; lower on a tie."""
    return upper if abs(upper.residual) < abs(lower.residual) else lower


def _about(value: float) -> str:
    """Write an input in dollars and cents, marking a rounded figure."""
    return _amount(value) if round(value, 2) == value else f"about {value:,.2f}"


def _round_end(lower: _StepEnd, upper: _StepEnd) -> _StepEnd:
    """Return the end a person would name: the shorter decimal of the two."""
    return upper if len(repr(upper.value)) <= len(repr(lower.value)) else lower


def _place(end: _StepEnd, ends: tuple[_StepEnd, _StepEnd]) -> str:
    """Describe an end relative to the step's round figure."""
    lower, upper = ends
    edge = _round_end(lower, upper)
    if end is edge:
        return _amount(edge.value)
    side = "below" if end is lower else "above"
    return f"just {side} {_amount(edge.value)}"


def _step_error(
    error: GraphSolverError,
    ends: tuple[_StepEnd, _StepEnd],
    var: str,
    output: str,
    target: float,
) -> GraphSolverError:
    """Restate bracket_exhausted in dollars, at the step's round figure."""
    lower, upper = ends
    edge = _round_end(lower, upper)
    other = "below" if edge is upper else "above"
    sides = [(f"just {other} it", lower if edge is upper else upper), ("at it", edge)]
    if edge is lower:
        sides.reverse()
    closer = _closer_end(lower, upper)
    under = "under" if closer.residual < 0 else "over"
    message = (
        f"{output} steps from {_exact_amount(lower.output)} to "
        f"{_exact_amount(upper.output)} at {var} {_amount(edge.value)} ("
        + "; ".join(f"{label}: {_exact_amount(end.output)}" for label, end in sides)
        + f"), skipping the target {_exact_amount(Fraction(repr(target)))}. "
        'Pass on_step="closer" to '
        f"get the closer side (here {_place(closer, ends)}, "
        f"{_exact_amount(abs(closer.residual))} {under} the target). This is "
        f"local evidence: another {var} elsewhere may come closer."
    )
    details = dict(error.details) | {
        "input": var,
        "output": output,
        "target": _detail_number(target),
        "neighbours": [
            {
                "input": _detail_number(end.value),
                "output": _detail_number(float(end.output)),
            }
            for end in ends
        ],
    }
    return GraphSolverError(
        message, code=error.code, stage=error.stage, details=details
    )


def _federal_arguments(tax_input: TaxReturnInput) -> dict:
    values = tax_input.model_dump(mode="json", include=set(TaxReturnInput.model_fields))
    if tax_input._ordinary_before_lift is not None:
        values["ordinary_dividends"] = tax_input._ordinary_before_lift
    if "qbi_is_sstb" not in tax_input.model_fields_set:
        values.pop("qbi_is_sstb", None)
    values["year"] = tax_input.year.value
    return values


class GraphBackend:
    """Backend using tax computation graph with autodiff and solver support.

    Every evaluating method applies the same rule as ``backend="graph"``: a
    state return outside graph scope raises ``UnsupportedReturnError`` before
    computing unless ``allow_unvalidated=True``.
    """

    name = "graph"
    supported_years = GRAPH_YEARS

    def __init__(self) -> None:
        """Initialize the graph backend."""
        self._available: bool | None = None

    def is_available(self) -> bool:
        """Check if graph backend is available."""
        if self._available is not None:
            return self._available
        try:
            from ..graphlib import Graph  # noqa: F401

            self._available = True
        except ImportError:
            self._available = False
        return self._available

    def _federal_estimate(self, arguments: dict) -> InterpretedTaxReturn:
        """Keep original decimal amounts and explicit keyword presence until preparation."""
        from ..federal.projection import project_2026

        return project_2026(**arguments)

    def _create_evaluator(self, tax_input: TaxReturnInput, *, exact: bool = True):
        """Create an exact evaluator unless the solver requests float arithmetic."""
        require_supported_inputs([tax_input])
        return _input_runtime(tax_input, exact=exact)

    def evaluate(
        self, tax_input: TaxReturnInput, *, allow_unvalidated: bool = False
    ) -> InterpretedTaxReturn:
        """Evaluate tax return using graph evaluator."""
        if not self.is_available():
            raise RuntimeError("Graph backend is not available")
        _require_validated(tax_input.year, tax_input.state, allow_unvalidated)
        if tax_input.year.value == 2026:
            return self._federal_estimate(_federal_arguments(tax_input))

        if tax_input.state and tax_input.state != OTSState.NONE:
            if tax_input.state not in STATE_FORM_NAMES:
                raise ValueError(
                    f"Graph backend does not support state returns for {tax_input.state.value}"
                )

        evaluator, _ = self._create_evaluator(tax_input)
        return self._evaluate_point(tax_input, evaluator)

    def _evaluate_point(
        self, tax_input: TaxReturnInput, evaluator
    ) -> InterpretedTaxReturn:
        if tax_input.state:
            _require_declared_outputs(
                tax_input.state,
                tax_input.year.value,
                tax_input.filing_status.value,
                state_output_lines(tax_input.state, tax_input.year.value),
            )

        # The resolved per-year graph always carries the full federal return, and
        # unset inputs read as 0, so every node in FEDERAL_OUTPUT_NODES is present
        # and evaluates — a missing one is a real graph defect and should surface,
        # not be swallowed to 0.
        result: dict[str, float | None] = {
            field: evaluator.eval(node) for node, field in FEDERAL_OUTPUT_NODES.items()
        }
        itemizes = evaluator.eval(USES_ITEMIZED_NODE) > 0
        _require_schedule_r_fact(tax_input, evaluator.eval(SCHEDULE_R_CREDIT_NODE))

        if not tax_input.eitc_determined and not _separate_credit_known_zero(tax_input):
            result["federal_earned_income_credit"] = None

        for field in _STATE_ZERO_FIELDS:
            result[field] = 0.0
        for field in _STATE_RATE_FIELDS:
            result[field] = None

        if tax_input.state and tax_input.state != OTSState.NONE:
            result.update(
                self._evaluate_state(evaluator, tax_input.state, tax_input.year.value)
            )
        requests = _derived_requests(tax_input.state, tax_input.year.value)
        values = evaluator.eval_derived(json.dumps([spec for _, spec in requests]))
        result.update(zip((field for field, _ in requests), values, strict=True))

        interpreted = InterpretedTaxReturn(**result)
        interpreted._federal_itemizes = itemizes
        if tax_input.splits_self_employment or (
            tax_input.self_employment_income > 0 and tax_input.qbi_is_sstb is None
        ):
            net = evaluator.eval(NET_QBI_NODE)
            require_form_8995(
                tax_input, evaluator.eval(PRE_QBI_TAXABLE_INCOME_NODE), net, None
            )
            if tax_input.splits_self_employment:
                interpreted._net_qbi = net
        interpreted._reported_lines = tuple(
            convention["id"]
            for convention in _line_conventions(tax_input.state, tax_input.year.value)
            if evaluator.eval(convention["node"]) >= 0.5
        )
        return interpreted

    def evaluate_batch(
        self,
        year: int,
        state: OTSState | None,
        inputs: dict[str, list[object]],
        statuses: list[str],
        mode: str = "cross",
        facts: list[dict[str, object]] | None = None,
        *,
        allow_unvalidated: bool = False,
        supplied: frozenset[str] | None = None,
        row_indices: Sequence[int] | None = None,
    ) -> dict[str, list[float | None]]:
        """Evaluate multiple scenarios efficiently using graph batch API.

        With mode="cross" (default), computes Cartesian product of inputs x statuses.
        With mode="zip", evaluates pre-formed scenarios by zipping input columns.
        ``facts`` (zip only) gives each row's active state facts.
        ``supplied`` names the fields the public caller passed: each row's
        ``model_fields_set``, so an omitted default is not an explicit value.
        ``row_indices`` numbers the rows in a refusal (default: batch order).
        """
        if facts is not None and mode != "zip":
            raise ValueError("Per-row state facts need mode='zip'")
        year = getattr(year, "value", year)
        if not self.is_available():
            raise RuntimeError("Graph backend is not available")
        _require_validated(year, state, allow_unvalidated)

        if state and state != OTSState.NONE:
            if state not in STATE_FORM_NAMES:
                raise ValueError(
                    f"Graph backend does not support state returns for {state.value}"
                )

        if mode == "cross":
            # A natural input fans out to several graph nodes, and the Rust
            # cross API treats every node column as an independent axis — so
            # the product must be taken here, at natural-name granularity,
            # and evaluated as tied rows. Axis order matches the Rust cross:
            # inputs outermost in dict order, statuses innermost.
            axis_names = list(inputs.keys())
            axis_values = [
                list(values) if values else [0.0] for values in inputs.values()
            ]
            expanded: dict[str, list[object]] = {name: [] for name in axis_names}
            expanded_statuses: list[str] = []
            for combo in itertools.product(*axis_values):
                for status in statuses:
                    for name, value in zip(axis_names, combo, strict=True):
                        expanded[name].append(value)
                    expanded_statuses.append(status)
            inputs = expanded
            statuses = expanded_statuses
            mode = "zip"

        if year == 2026:
            from ..federal.projection import federal_batch

            return federal_batch(
                state, inputs, statuses, mode, facts, supplied, row_indices
            )
        # Normalize each materialized row through TaxReturnInput so the batch
        # path applies the same validators (the qualified>ordinary dividend
        # lift) and computed fields (schedule_se_ss_wages, Schedule SE line 8a)
        # that evaluate_return() applies via the single-scenario model. Rows are
        # concrete here — cross mode expanded to zip above — so each entry in
        # `statuses` pairs with one value per column, and the status-dependent
        # line-8a derivation can be done per row on the Python side.
        model_fields = set(TaxReturnInput.model_fields)
        scenario_fields = [name for name in inputs if name in model_fields]
        tax_inputs = [
            TaxReturnInput(
                year=year,
                state=state or OTSState.NONE,
                filing_status=status,
                **{name: inputs[name][i] for name in scenario_fields},
            )
            for i, status in enumerate(statuses)
        ]
        if supplied is not None:
            tax_inputs = [
                with_fields_set(tax_input, supplied) for tax_input in tax_inputs
            ]
        # Checked on the normalized rows, so a value the input model refuses
        # (a Schedule 1-A amount before 2025) raises its ValueError first, as
        # the single-return path does.
        if facts is not None:
            for tax_input, row_facts in zip(tax_inputs, facts, strict=True):
                tax_input._state_facts = dict(row_facts)
        require_supported_inputs(tax_inputs)
        if state:
            fields = state_output_lines(state, year)
            for status in dict.fromkeys(
                tax_input.filing_status.value for tax_input in tax_inputs
            ):
                _require_declared_outputs(state, year, status, fields)
        fact_rows = [_fact_node_values(tax_input) for tax_input in tax_inputs]
        normalized: dict[str, list[float]] = {}
        for tax_input in tax_inputs:
            for name, value in _natural_values(tax_input).items():
                normalized.setdefault(name, []).append(float(value))
        inputs = normalized

        graph = _load_exact_graph(year)

        graph_inputs = {}
        form = _form_for(state, year)
        bound_facts = (
            {fact["node"]: fact for fact in form["facts"] if fact["kind"] == "bound"}
            if form
            else {}
        )
        for natural_name, values in inputs.items():
            node_names = _lowered_input_nodes(natural_name, state, year)
            _require_input_nodes(natural_name, node_names, state, year)
            for node_name in node_names:
                if fact := bound_facts.get(node_name):
                    applicable = {policy["status"] for policy in fact["policies"]}
                    graph_inputs[node_name] = [
                        value
                        if row.filing_status.value in applicable
                        and (value != 0 or natural_name in row.model_fields_set)
                        else None
                        for value, row in zip(values, tax_inputs, strict=True)
                    ]
                else:
                    graph_inputs[node_name] = values
        for node_name in sorted({node for row in fact_rows for node in row}):
            if node_name in graph_inputs:
                raise RuntimeError(f"A state fact and an input both set {node_name!r}")
            graph_inputs[node_name] = [row.get(node_name) for row in fact_rows]

        # Output contract as (node, field) pairs — the same federal node->field
        # map the single path uses (so federal_amt is actually requested, not
        # zero-filled), plus this state's output lines resolved through the
        # shared helper. A pair list, not a dict: one node can feed two fields
        # (CT/NE/NM reuse us_1040_L11_agi for both federal and state AGI),
        # which the single path handles by evaluating that node into each.
        output_pairs: list[tuple[str, str]] = list(FEDERAL_OUTPUT_NODES.items())
        output_pairs.append((FEDERAL_BRACKET_RATE_NODE, "federal_tax_bracket"))
        output_pairs.append((USES_ITEMIZED_NODE, FEDERAL_ITEMIZES))
        output_pairs.append((PRE_QBI_TAXABLE_INCOME_NODE, _PRE_QBI))
        output_pairs.append((NET_QBI_NODE, NET_QBI))
        output_pairs.append((SCHEDULE_R_CREDIT_NODE, _SCHEDULE_R_COLUMN))
        if state and state != OTSState.NONE:
            state_form = STATE_FORM_NAMES.get(state)
            if state_form:
                for key, line in state_output_lines(state, year).items():
                    output_pairs.append((_state_output_node(state_form, line), key))
        conventions = _line_conventions(state, year)
        for convention in conventions:
            output_pairs.append(
                (convention["node"], f"{_LINE_PREFIX}{convention['id']}")
            )

        requested_nodes = list(dict.fromkeys(node for node, _ in output_pairs))

        # Reject a requested output node that isn't in the graph rather than let
        # eval_scenarios silently return a 0.0 column for it (the failure mode
        # that returned state_adjusted_gross_income=0 for imported federal AGI).
        graph_nodes = set(graph.node_names())
        missing_outputs = sorted(n for n in requested_nodes if n not in graph_nodes)
        if missing_outputs:
            raise RuntimeError(
                "Graph backend output contract error: requested output nodes "
                f"absent from the resolved graph: {missing_outputs}"
            )

        # Rows are concrete by now (cross mode expanded above); the exact batch
        # evaluates each one as the scalar path does, in parallel, with the
        # same exact differences and derived values.
        differences = {}
        for natural_name in _EXACT_DIFFERENCES:
            pairs = [_difference_operands(row, natural_name) for row in tax_inputs]
            for node_name in _lowered_input_nodes(natural_name, state, year):
                graph_inputs.pop(node_name, None)
                differences[node_name] = (
                    [minuend for minuend, _ in pairs],
                    [subtrahend for _, subtrahend in pairs],
                )
        requests = _derived_requests(state, year)
        graph_statuses = [FILING_STATUS_MAP.get(s, s) for s in statuses]
        status_col, input_cols, output_cols, derived_rows = graph.eval_scenarios_zip(
            graph_inputs,
            graph_statuses,
            requested_nodes,
            differences=differences,
            derived=json.dumps([spec for _, spec in requests]),
        )

        # Build final dictionary
        rev_fs_map = {v: k.value for k, v in FILING_STATUS_MAP.items()}
        final_results = {"filing_status": [rev_fs_map.get(s, s) for s in status_col]}

        # Translate graph input names back to natural names if possible
        rev_federal = {}
        for nat, nodes in NATURAL_TO_NODES.items():
            for node in nodes:
                rev_federal.setdefault(node, nat)
        rev_state = {v: k for k, v in state_natural_to_node(state, year).items()}

        for node_name, values in input_cols.items():
            natural_name = (
                rev_federal.get(node_name) or rev_state.get(node_name) or node_name
            )
            final_results[natural_name] = values

        # Map each (node, field) pair back — a node feeding two fields sets both.
        for node_name, field in output_pairs:
            final_results[field] = output_cols[node_name]

        positions = range(len(tax_inputs)) if row_indices is None else row_indices
        for row_index, tax_input, credit in zip(
            positions,
            tax_inputs,
            final_results.pop(_SCHEDULE_R_COLUMN),
            strict=True,
        ):
            _require_schedule_r_fact(tax_input, credit, row_index)

        count = len(status_col)
        final_results["federal_earned_income_credit"] = [
            credit
            if tax_input.eitc_determined or _separate_credit_known_zero(tax_input)
            else None
            for credit, tax_input in zip(
                final_results["federal_earned_income_credit"], tax_inputs, strict=True
            )
        ]
        final_results[FEDERAL_ITEMIZES] = [
            value > 0 for value in final_results[FEDERAL_ITEMIZES]
        ]
        indices = range(count) if row_indices is None else row_indices
        for tax_input, pre_qbi, net, index in zip(
            tax_inputs,
            final_results.pop(_PRE_QBI),
            final_results[NET_QBI],
            indices,
            strict=True,
        ):
            require_form_8995(tax_input, pre_qbi, net, index)
        final_results[NET_QBI] = [
            net if tax_input.splits_self_employment else None
            for net, tax_input in zip(final_results[NET_QBI], tax_inputs, strict=True)
        ]
        flags = {
            convention["id"]: final_results.pop(f"{_LINE_PREFIX}{convention['id']}")
            for convention in conventions
        }
        final_results[REPORTED_LINES] = [
            tuple(ident for ident, column in flags.items() if column[row] >= 0.5)
            for row in range(len(status_col))
        ]

        # Derived fields: the same exact definitions as the single path.
        for field in _STATE_ZERO_FIELDS:
            final_results.setdefault(field, [0.0] * count)
        for field in _STATE_RATE_FIELDS:
            final_results[field] = [None] * count
        for index, (field, _) in enumerate(requests):
            final_results[field] = [row[index] for row in derived_rows]

        return final_results

    def _evaluate_state(
        self, evaluator, state: OTSState, year: int
    ) -> dict[str, float] | None:
        """Evaluate state outputs from linked graph."""
        if state not in STATE_FORM_NAMES:
            raise ValueError(f"Graph backend does not support state: {state.value}")

        form_name = STATE_FORM_NAMES[state]
        return {
            result_key: evaluator.eval(_state_output_node(form_name, line_name))
            for result_key, line_name in state_output_lines(state, year).items()
        }

    def _resolve_input_node(
        self, tax_input: TaxReturnInput, var: str, output_node: str | None = None
    ) -> str:
        """Resolve the graph input node for a natural variable.

        Prefers federal vs state mappings based on the output node namespace.
        """
        if isinstance(var, str) and var.startswith(_ALL_KNOWN_PREFIXES):
            return var

        state_mapping = state_natural_to_node(tax_input.state, tax_input.year.value)
        federal_node = NATURAL_TO_NODE.get(var)
        state_node = state_mapping.get(var)

        if output_node and output_node.startswith("us_"):
            input_node = federal_node or state_node
        elif output_node and output_node.startswith(_STATE_PREFIXES):
            input_node = state_node or federal_node
        else:
            input_node = state_node or federal_node

        if input_node:
            return input_node

        input_node = var
        if not isinstance(input_node, str):
            input_node = str(input_node)
        if not input_node.startswith(_ALL_KNOWN_PREFIXES):
            input_node = f"us_1040_{input_node}"
        return input_node

    def _input_nodes(
        self, tax_input: TaxReturnInput, var: str, output_node: str | None = None
    ) -> list[str]:
        """Every graph node a natural input is written to.

        `_create_evaluator` fans one natural input out to several nodes —
        `w2_income` reaches both the 1040 wage line and Form 8959's Medicare
        wages. A derivative or solve with respect to that natural input has to
        account for all of them, so this returns the same set evaluation
        writes; resolving a single "primary" node instead is what let the
        derivative silently omit every subordinate form.

        Federal and state nodes are both included. A node that cannot
        influence the requested output simply contributes a zero partial, so
        there is no need to guess which namespace the caller meant.

        DERIVED naturals count as well. `schedule_se_ss_wages` is computed from
        `w2_income`, so evaluation writes the filer's wages to Schedule SE line 5a
        and the shared social security wage base couples W2 to SE tax — but the
        node is filed under the derived natural's own key, so a gradient that
        consulted only `NATURAL_TO_NODES[var]` dropped that coupling entirely
        (tenforty-hrp). Only derivations with a unit slope contribute: an adjoint
        sum is unweighted, so a factor other than 0 or 1 could not be represented
        here — `derived_chain_factor` raises on one rather than let it be counted
        wrong or dropped in silence.

        This reaches `solve` as well, which names the same nodes and assigns the
        candidate to every one of them. Omitting the derived node left the solver
        searching a function the library does not compute, and converging on a
        point that is not a root.

        The result is deduplicated. Evaluation is idempotent to a repeated
        node — assigning it twice leaves the same value — but `gradient_sum`
        adds one adjoint per name, so a node named twice would have its
        contribution counted twice. The mapping tables are maintained by hand,
        so the two must not be allowed to disagree.
        """
        if isinstance(var, str) and var.startswith(_ALL_KNOWN_PREFIXES):
            if tax_input.social_security_benefits > 0 and var in _BENEFIT_AXES:
                raise UnsupportedInputError(
                    f"{var} covers {_BENEFIT_AXES[var]}. The state already subtracts taxable "
                    "benefits. Vary social_security_benefits instead.",
                    code="invalid_axis",
                    identifier=var,
                    details={"input": var},
                )
            return [var]

        _require_owner_axis(tax_input, var)
        nodes = _lowered_input_nodes(var, tax_input.state, tax_input.year.value)
        if var in _FEDERAL_LAW_NATURALS and not _reads_nonzero(var, nodes):
            raise NotImplementedError(
                f"Graph backend cannot vary {var}: the federal return does not "
                "read it yet, so a derivative or solution would omit its federal "
                "effect."
            )

        for derived, source in DERIVED_NATURAL_SOURCES:
            if source != var:
                continue
            if derived in _HOUSEHOLD_SUMS:
                # The household total is the pair's sum, so it moves dollar for
                # dollar with either spouse's amount.
                if tax_input.splits_self_employment:
                    nodes.extend(
                        _lowered_input_nodes(
                            derived, tax_input.state, tax_input.year.value
                        )
                    )
            elif derived_chain_factor(tax_input, derived, source) == 1.0:
                nodes.extend(NATURAL_TO_NODES.get(derived, []))

        if nodes:
            return list(dict.fromkeys(nodes))

        return [self._resolve_input_node(tax_input, var, output_node)]

    def _output_nodes(
        self, tax_input: TaxReturnInput, output: str, *, eic_may_stay_open: bool = False
    ) -> list[str]:
        """Resolve an output for a derivative or solve, refusing an unknown EIC.

        ``eic_may_stay_open`` lets a solve through where ``_eic_left_open``
        holds; the solve then checks its answer instead.
        """
        nodes = self._resolve_output_nodes(tax_input, output)
        if not (eic_may_stay_open and _eic_left_open(tax_input, nodes)) and not (
            not eic_may_stay_open and _separate_credit_known_zero(tax_input)
        ):
            _require_eic_determined_for(tax_input, nodes, output)
        _require_declared_outputs(
            tax_input.state, tax_input.year.value, tax_input.filing_status.value, nodes
        )
        return nodes

    def _resolve_output_nodes(
        self, tax_input: TaxReturnInput, output: str
    ) -> list[str]:
        """Resolve a public output to the graph nodes whose sum it denotes."""
        if output.startswith(_ALL_KNOWN_PREFIXES):
            return [output]

        has_state = bool(tax_input.state and tax_input.state != OTSState.NONE)
        if output == "total_tax":
            nodes = [_FEDERAL_FIELD_TO_NODE["federal_total_tax"]]
            if has_state:
                nodes.append(
                    _state_output_node_for_field(
                        tax_input.state, "state_total_tax", tax_input.year.value
                    )
                )
            return nodes

        federal_node = _FEDERAL_FIELD_TO_NODE.get(output)
        if federal_node:
            return [federal_node]

        if output.startswith("state_"):
            if not has_state:
                raise ValueError(f"Output {output!r} requires a state return")
            return [
                _state_output_node_for_field(
                    tax_input.state, output, tax_input.year.value
                )
            ]

        for line, natural in LINE_TO_NATURAL.items():
            if natural == output:
                return [f"us_1040_{line}"]

        return [f"us_1040_{output}"]

    def gradient(
        self,
        tax_input: TaxReturnInput,
        output: str,
        wrt: str,
        *,
        allow_unvalidated: bool = False,
    ) -> float | None:
        """Compute sensitivity, using planning tangents for tax-table quantization."""
        if not self.is_available():
            return None
        _require_validated(tax_input.year, tax_input.state, allow_unvalidated)
        if tax_input.year.value == 2026:
            from ..federal.projection import projected_marginal_rate

            return projected_marginal_rate(
                **_federal_arguments(tax_input), output=output, wrt=wrt
            )

        evaluator, _ = self._create_evaluator(tax_input)
        return self._gradient_at(tax_input, evaluator, output, wrt)

    def _gradient_at(self, tax_input, evaluator, output, wrt):
        _require_schedule_r_planning_fact(tax_input, evaluator)
        output_nodes = self._output_nodes(tax_input, output)
        _require_federal_planning_output(tax_input, output, output_nodes)
        input_nodes = self._input_nodes(tax_input, wrt, output_nodes[0])
        _require_prepared_amounts_fixed(tax_input, input_nodes)
        _require_declared_axes(tax_input.year.value, input_nodes)
        _require_declared_perturbation_ownership(tax_input, output_nodes, input_nodes)
        _require_planning_facts(tax_input, output_nodes)

        if not _special_gain_axes_with_loss(tax_input).isdisjoint(input_nodes):
            raise UnsupportedInputError(
                f"Increasing {wrt} requires netting the loss in "
                "short_term_capital_gains against special-rate gains. "
                "That calculation is unsupported.",
                code="special_rate_gain_with_loss",
                identifier="short_term_capital_gains",
            )

        for nodes, fact, condition, field in _missing_marginal_facts(
            tax_input, output_nodes
        ):
            if not set(nodes).isdisjoint(input_nodes):
                raise _required_fact_error(
                    tax_input.state.value, fact, condition, field, None
                )
        try:
            return evaluator._planning_rate(output_nodes, input_nodes)
        except (ValueError, OverflowError) as error:
            raise GraphDirectionalError(
                f"Cannot determine the marginal rate of {output} with respect to {wrt}: {error}",
                code="planning_rate_unavailable",
                stage="directional",
                field=wrt,
                identifier=output,
            ) from error

    def _check_rate_point(self, tax_input, evaluator, output_nodes):
        """Separate an invalid output from an unavailable planning direction."""
        try:
            for node in output_nodes:
                evaluator.eval(node)
        except GraphResourceError:
            # A cold root can exceed one operation budget even when the
            # return fits by sharing work across its earlier outputs. Replay
            # that exact order, then check any additional raw lines too.
            fresh, _ = self._create_evaluator(tax_input)
            self._evaluate_point(tax_input, fresh)
            for node in output_nodes:
                fresh.eval(node)

    def gradients(
        self, tax_input: TaxReturnInput, output: str, *, allow_unvalidated: bool = False
    ) -> dict[str, float | None] | None:
        """Compute gradients for every continuous public input.

        Each axis uses the scalar planning rule on the same exact inputs.
        A missing fact or unavailable direction leaves that entry unset.
        """
        if not self.is_available():
            return None
        _require_validated(tax_input.year, tax_input.state, allow_unvalidated)
        if tax_input.year.value == 2026:
            from ..federal.projection import projected_marginal_rates

            return projected_marginal_rates(
                **_federal_arguments(tax_input), output=output
            )

        evaluator, _ = self._create_evaluator(tax_input)
        return self._gradients_at(tax_input, evaluator, output)

    def _gradients_at(self, tax_input, evaluator, output):
        _require_schedule_r_planning_fact(tax_input, evaluator)
        output_nodes = self._output_nodes(tax_input, output)
        _require_federal_planning_output(tax_input, output, output_nodes)
        _require_declared_perturbation_ownership(tax_input, output_nodes, None)
        _require_planning_facts(tax_input, output_nodes)
        state_mapping = state_natural_to_node(tax_input.state, tax_input.year.value)
        year = tax_input.year.value
        split = tax_input.splits_self_employment
        natural_names = [
            name
            for name, field in TaxReturnInput.model_fields.items()
            if (
                (
                    field.annotation in (float, float | None)
                    and name not in SE_OWNER_INPUTS
                    and (federal_nodes_for(name, year) or name in state_mapping)
                )
                or (split and name in SE_OWNER_INPUTS)
            )
            and not (
                name == "itemized_deductions" and tax_input.federal_itemized is not None
            )
            and not (split and name == "self_employment_income")
        ]
        input_groups = [
            self._input_nodes(tax_input, name, output_nodes[0])
            for name in natural_names
        ]
        blocked = {
            node
            for nodes, *_ in _missing_marginal_facts(tax_input, output_nodes)
            for node in nodes
        }
        blocked.update(_special_gain_axes_with_loss(tax_input))
        available = {
            name: nodes
            for name, nodes in zip(natural_names, input_groups, strict=True)
            if blocked.isdisjoint(nodes)
        }
        values = evaluator._planning_rates(output_nodes, list(available.values()))
        if None in values:
            self._check_rate_point(tax_input, evaluator, output_nodes)
        rates = dict(zip(available, values, strict=True))
        return {name: rates.get(name) for name in natural_names}

    def solve(
        self,
        tax_input: TaxReturnInput,
        output: str,
        target: float,
        var: str,
        *,
        allow_unvalidated: bool = False,
        rebuild: Callable[[float], TaxReturnInput] | None = None,
        original_ordinary: float | None = None,
        on_step: str = "raise",
    ) -> float | SolveResult | None:
        """Solve for an input value whose output is within tolerance of the target.

        On a natural amount axis the search is exact: it probes outward from
        the input's current value (within [0, max(2**50, value)]) for two
        inputs whose exact outputs straddle the target, bisects between them,
        and accepts an input whose exact output is within SOLVE_TOLERANCE of
        the target's shortest round-trip decimal, inclusively. The accepted
        input is replayed through public evaluation before it is returned.

        Raises GraphSolverError with code ``no_bracket`` when the probes found
        no sign change, ``bracket_exhausted`` when two adjacent float inputs
        straddle the target and neither is within tolerance (details carry
        both endpoints; this is evidence about that local interval only),
        ``iteration_limit``, or ``replay_mismatch``. Returns None only when
        the graph backend is unavailable.

        ``on_step="closer"`` returns a ``SolveResult`` instead of a float, and
        where ``bracket_exhausted`` would be raised returns the end of that
        step whose output is closer to the target (the lower input on a tie),
        re-evaluated exactly and replayed publicly; see ``solve_for_income``.

        ``rebuild`` makes the public return for a candidate value (default: a
        validated copy of ``tax_input``); ``original_ordinary`` is the ordinary
        dividends before any lift to qualified dividends (default: the model's).
        """
        if not self.is_available():
            return None
        if on_step not in ("raise", "closer"):
            raise GraphInputError(
                f"on_step must be 'raise' or 'closer', not {on_step!r}.",
                code="invalid_config",
                stage="prepare",
                details={"input": "on_step"},
            )
        _require_validated(tax_input.year, tax_input.state, allow_unvalidated)
        if tax_input.year.value == 2026:
            raise UnsupportedReturnError(
                "Use tenforty.solve_for_income for 2026 so each trial retains the supplied facts",
                code="federal_out_of_scope",
                identifier="solve_for_income",
            )

        if not math.isfinite(target):
            raise GraphInputError(
                f"target_tax must be a finite number, not {target!r}.",
                code="nonfinite_input",
                stage="prepare",
                details={"input": "target_tax"},
            )
        # The return's own facts and invariants are checked before any
        # question about the solve, as they always were.
        require_supported_inputs([tax_input])

        output_nodes, scale, field = self._solve_output(
            tax_input, output, eic_may_stay_open=True
        )
        eic_open = _eic_left_open(tax_input, output_nodes)
        _require_federal_planning_output(tax_input, output, output_nodes)
        input_nodes = self._solve_input_nodes(tax_input, var, output_nodes[0])
        _require_declared_perturbation_ownership(tax_input, output_nodes, input_nodes)

        _require_planning_facts(tax_input, output_nodes)
        if _float_solve_exception(tax_input, var):
            _require_float_solve_bounded(tax_input, var, input_nodes)
            if eic_open:
                _require_eic_determined_for(tax_input, output_nodes, output)
            if on_step != "raise":
                raise GraphInputError(
                    f"This solve of {output} along {var} uses the float solver "
                    "(a line alias or graph node as the input, or a state outside "
                    "graph scope), which has no step to report, so on_step must "
                    "be 'raise'.",
                    code="invalid_config",
                    stage="prepare",
                    details={"input": "on_step"},
                )
            answer = self._float_solve(
                tax_input, output_nodes, float(target) / scale, var, input_nodes
            )
            _require_planning_facts_at(
                tax_input, output_nodes, var, input_nodes, [answer]
            )
            return answer
        if (
            TaxReturnInput.model_fields[var].annotation is not float
            and var not in SE_OWNER_INPUTS
        ):
            raise GraphInputError(
                f"{var} is not a dollar amount; the solve varies dollar amounts only.",
                code="invalid_axis",
                stage="prepare",
                details={"input": var},
            )
        if rebuild is None:
            rebuild = _validated_copy(tax_input, var)
        if original_ordinary is None:
            original_ordinary = tax_input.ordinary_dividends
        solution = self._exact_solve(
            tax_input,
            output_nodes,
            (float(target), scale, field),
            var,
            rebuild,
            original_ordinary,
            input_nodes,
            output=output,
            on_step=on_step,
            eic_open=eic_open,
        )
        # Where the absent facts cannot move the output at the answer, the
        # answer holds under every value they could take. On on_step="closer"
        # the value is the hit or the closer end of the step, both checked.
        _require_planning_facts_at(
            tax_input, output_nodes, var, input_nodes, [solution.value], rebuild
        )
        return solution if on_step == "closer" else solution.value

    def _solve_input_nodes(
        self, tax_input: TaxReturnInput, var: str, output_node: str
    ) -> list[str]:
        """Resolve and check a solve axis, refusing a bad one with a typed error."""
        try:
            input_nodes = self._input_nodes(tax_input, var, output_node)
        except NotImplementedError as error:
            if getattr(error, "code", None):
                raise
            raise UnsupportedInputError(
                str(error), code="invalid_axis", details={"input": var}
            ) from None
        _require_known_input(tax_input, var, input_nodes)
        try:
            _require_prepared_amounts_fixed(tax_input, input_nodes)
        except ValueError as error:
            if getattr(error, "code", None):
                raise
            raise GraphInputError(
                str(error), code="invalid_axis", stage="prepare", details={"input": var}
            ) from None
        try:
            _require_declared_axes(tax_input.year.value, input_nodes)
        except ValueError as error:
            raise GraphInputError(
                str(error),
                code="discrete_axis",
                stage="prepare",
                details={"input": var},
            ) from None
        return input_nodes

    def _solve_output(
        self, tax_input: TaxReturnInput, output: str, *, eic_may_stay_open: bool = False
    ) -> tuple[list[str], int, str | None]:
        """Resolve a solve output to nodes, the public field's scale, and the field.

        A public field's value is a fixed multiple of the sum of its nodes
        (the bracket percentages are the rate node times 100), or it cannot be
        solved: a ratio, or lines with different signs, is refused.
        """
        derived = dict(_derived_requests(tax_input.state, tax_input.year.value))
        if output in _UNSOLVABLE_OUTPUTS and output not in derived:
            derived[output] = {"ratio_percent": {}}
        if output in derived:
            spec = derived[output]
            terms = spec.get("linear")
            scales = {coefficient for _, coefficient in terms or ()}
            if terms is None or len(scales) != 1 or 0 in scales:
                raise GraphInputError(
                    f"{output} is not a fixed multiple of a sum of graph lines, so "
                    "it cannot be solved for; solve for a tax line instead.",
                    code="invalid_config",
                    stage="prepare",
                    details={"output": output},
                )
            nodes = [node for node, _ in terms]
            if not (eic_may_stay_open and _eic_left_open(tax_input, nodes)):
                _require_eic_determined_for(tax_input, nodes, output)
            _require_declared_outputs(
                tax_input.state,
                tax_input.year.value,
                tax_input.filing_status.value,
                nodes,
            )
            return nodes, scales.pop(), output
        try:
            resolved = self._resolve_output_nodes(tax_input, output)
        except ValueError as error:
            if getattr(error, "code", None):
                raise
            resolved, reason = [], f" {error}."
        else:
            reason = ""
        known = _graph_node_names(tax_input.year.value)
        if not resolved or not all(node in known for node in resolved):
            accepted = sorted(
                {"total_tax", *_FEDERAL_FIELD_TO_NODE, *derived}
                | set(
                    state_output_lines(tax_input.state, tax_input.year.value)
                    if tax_input.state and tax_input.state != OTSState.NONE
                    else ()
                )
            )
            raise GraphInputError(
                f"output {output!r} is not an output of this return.{reason} Pass "
                f"a result field ({', '.join(accepted)}) or a graph line name.",
                code="unknown_output",
                stage="prepare",
                details={"output": output},
            )
        nodes = self._output_nodes(
            tax_input, output, eic_may_stay_open=eic_may_stay_open
        )
        public = output in InterpretedTaxReturn.model_fields
        return nodes, 1, output if public else None

    def _exact_solve(
        self,
        tax_input: TaxReturnInput,
        output_nodes: list[str],
        question: tuple[float, int, str | None],
        var: str,
        rebuild: Callable[[float], TaxReturnInput],
        original_ordinary: float,
        input_nodes: list[str],
        *,
        output: str,
        on_step: str = "raise",
        eic_open: bool = False,
    ) -> SolveResult:
        from .._exact_federal_qa import solve_row
        from ..solve_tolerance import SOLVE_TOLERANCE

        target, scale, field = question
        public_target = Fraction(repr(target))
        seed = float(getattr(tax_input, var))
        missing = tax_input.missing_eic_fact
        if eic_open:
            # An undetermined credit is 0 on these returns, which is exactly
            # the graph's input for a filer who cannot claim it. The answer is
            # replayed on the caller's own return and checked for every fact.
            tax_input = _with_eic_facts(tax_input, False)
        domain = _solve_domain(tax_input, var, seed)
        row = functools.partial(
            solve_row,
            tax_input,
            original_ordinary=original_ordinary,
            outputs=tuple(output_nodes),
            axis=var,
            target=public_target / scale,
            tolerance=SOLVE_TOLERANCE / scale,
            seed=seed,
            domain=domain,
        )

        def gives(model: TaxReturnInput, value: float, exact_output: Fraction) -> bool:
            """Whether a fresh native trial and replay of value gives exactly this.

            One seed-only trial with zero inclusive tolerance against the
            exact output: accepted (and freshly replayed natively) only if
            the output is that value exactly. A refusal at the input (a
            failed invariant, a missing fact) raises as it would in a search.
            """
            reply = solve_row(
                model,
                original_ordinary=original_ordinary,
                outputs=tuple(output_nodes),
                axis=var,
                target=exact_output / scale,
                tolerance=Fraction(0),
                seed=value,
                domain=domain,
                phase="seed",
            )
            return "result" in reply

        def require_eic_irrelevant(value: float, exact_output: Fraction, where: str):
            """Refuse an input whose exact output changes with the EIC facts.

            Eligible with 0 to 3 qualifying children (the credit counts at
            most 3) must each give the exact output the search found with
            the credit counted as 0.
            """
            counts = (
                (tax_input.num_eitc_children,)
                if tax_input.separate_eic_route is not None
                and tax_input.num_eitc_children is not None
                else range(4)
            )
            for children in counts:
                if not gives(
                    _with_eic_facts(tax_input, True, children), value, exact_output
                ):
                    raise UnsupportedInputError(
                        f"At {var} {where}, where the solve ended, {output} "
                        "depends on the federal earned income credit: pass "
                        "eitc_eligible=False if the filer cannot claim it, or "
                        "eitc_eligible=True with num_eitc_children.",
                        code="required_fact",
                        identifier=missing,
                        details={"input": var, "value": _detail_number(value)},
                    )

        step = None
        try:
            # The starting input first, exactly, before any proposal work: an
            # accepted start never runs the float solver.
            reply = row(phase="seed")
            if "seed" in reply:
                # The start is within the domain but off target.
                proposal, note = self._proposal(
                    tax_input,
                    output_nodes,
                    target / scale,
                    var,
                    input_nodes,
                    domain,
                )
                reply = row(phase="after_seed", proposal=proposal, proposal_note=note)
        except GraphSolverError as error:
            if error.code != "bracket_exhausted":
                raise _solver_error_for(error, var, seed, domain, eic_open) from None
            step = _step_ends(error, public_target, scale)
            if eic_open:
                for end in step:
                    require_eic_irrelevant(end.value, end.output, _place(end, step))
            # Both ends are reported (details["neighbours"]) or returned (the
            # closer one): their outputs must not hang on an absent fact.
            _require_planning_facts_at(
                tax_input,
                output_nodes,
                var,
                input_nodes,
                [end.value for end in step],
                rebuild,
            )
            if on_step == "raise":
                raise _step_error(error, step, var, output, target) from None
        except GraphInputError as error:
            if error.code == "invariant_failed":
                raise _held_fact_refusal(tax_input, var, error) from None
            if error.code != "invalid_axis":
                raise
            raise GraphInputError(
                f"This return has no line that reads {var} as an amount the "
                "solve can vary.",
                code="invalid_axis",
                stage=error.stage,
                details={"input": var},
            ) from None
        if step is None:
            result = reply["result"]
            solution = struct.unpack(">d", bytes.fromhex(result["bits"]))[0]
            residual = scale * Fraction(
                int(result["residual"]["n"]), int(result["residual"]["d"])
            )
            if abs(residual) > SOLVE_TOLERANCE:
                raise self._replay_mismatch(var)
        else:
            chosen = _closer_end(*step)
            solution, residual = chosen.value, chosen.residual
            # The search does not replay an exhausted bracket's ends; the
            # chosen one gets a fresh native trial and replay of its output.
            if not gives(tax_input, solution, chosen.output):
                raise self._replay_mismatch(var, native=True)
        exact_output = public_target + residual
        if step is None and solution > domain[0]:
            # Narrow an exact plateau on this branch. Ordered positive
            # binary64 encodings give adjacent endpoints even near zero.
            def same_output(value):
                try:
                    return gives(tax_input, value, exact_output)
                except GraphInputError as error:
                    if error.code not in ("required_fact", "invariant_failed"):
                        raise
                    return False

            solution = _plateau_start(solution, domain[0], same_output)
        if eic_open and step is None:
            require_eic_irrelevant(solution, exact_output, _about(solution))
        replay_input = rebuild(solution)
        public = self._replayed_output(replay_input, output_nodes, field)
        if public != float(exact_output):
            raise self._replay_mismatch(var)
        return SolveResult(
            value=solution,
            output_value=public,
            target=target,
            residual=float(residual),
            hit=step is None,
            step=None
            if step is None
            else tuple((end.value, float(end.output)) for end in step),
        )

    @staticmethod
    def _replay_mismatch(var: str, *, native: bool = False) -> GraphSolverError:
        return GraphSolverError(
            f"A fresh exact evaluation of the chosen {var} does not reproduce "
            "the output the search recorded."
            if native
            else f"The public evaluation of the solved {var} does not reproduce "
            "the exact solve's output.",
            code="replay_mismatch",
            stage="replay",
            details={"input": var},
        )

    def _replayed_output(
        self, replay_input: TaxReturnInput, output_nodes: list[str], field: str | None
    ) -> float:
        """Evaluate a solved return publicly and read the requested output.

        A public field is read from the result evaluate returns. A raw node
        or line, which has no field, is read from the exact evaluator, its
        nodes summed exactly and rounded once.
        """
        result = self.evaluate(replay_input, allow_unvalidated=True)
        if field is not None:
            return getattr(result, field)
        evaluator, _ = self._create_evaluator(replay_input)
        spec = {"linear": [[node, 1] for node in output_nodes]}
        return evaluator.eval_derived(json.dumps([spec]))[0]

    def _proposal(
        self,
        tax_input: TaxReturnInput,
        output_nodes: list[str],
        target: float,
        var: str,
        input_nodes: list[str],
        domain: tuple[float, float],
    ) -> tuple[float | None, str]:
        """Return an untrusted candidate and the note for when there is none.

        The float graph has no node for some state-only inputs; there is then
        no proposer, and the search alone decides.
        """
        known = _graph_node_names(tax_input.year.value)
        if not all(node in known for node in input_nodes):
            return None, "unavailable"
        proposal = self._float_proposal(
            tax_input, output_nodes, target, var, input_nodes, domain
        )
        return proposal, "not_converged"

    def _float_proposal(
        self,
        tax_input: TaxReturnInput,
        output_nodes: list[str],
        target: float,
        var: str,
        input_nodes: list[str],
        domain: tuple[float, float],
    ) -> float | None:
        """Ask the float solver, capped, for an untrusted candidate input.

        None when it reports one of its documented search failures (no
        progress, its iteration cap) or returns a non-finite value. Any
        other error propagates. The candidate is only a hint: the exact
        solve tries it after the starting input and accepts it only through
        its own exact trial and replays.
        """
        evaluator, _ = self._create_evaluator(tax_input, exact=False)
        # The float solver's own starting guess, kept inside the exact
        # search's domain (finite whenever the request's values are).
        lower, upper = domain
        guess = min(max(_float_guess(tax_input, var, target), lower), upper)
        try:
            proposal = evaluator.solve_multi_output(
                output_nodes,
                target,
                input_nodes,
                guess,
                max_iterations=PROPOSAL_ITERATIONS,
            )
        except GraphSolverError as error:
            if error.code in ("iteration_limit", "no_progress"):
                return None
            raise
        return proposal if math.isfinite(proposal) else None

    def _float_solve(
        self,
        tax_input: TaxReturnInput,
        output_nodes: list[str],
        target: float,
        var: str,
        input_nodes: list[str],
    ) -> float:
        """Newton's method on float slopes, for axes the exact solve does not take."""
        evaluator, _ = self._create_evaluator(tax_input, exact=False)
        solution = evaluator.solve_multi_output(
            output_nodes, target, input_nodes, _float_guess(tax_input, var, target)
        )
        if solution <= 0:
            return solution

        def amount(value):
            for node in input_nodes:
                evaluator.set(node, value)
            return sum(evaluator.eval(node) for node in output_nodes)

        found = amount(solution)
        return _plateau_start(solution, 0.0, lambda value: amount(value) == found)


def _plateau_start(hit: float, lower: float, matches: Callable[[float], bool]) -> float:
    """Find the left edge of a sampled flat branch on the nonnegative float grid."""
    previous = math.nextafter(hit, lower)
    if not matches(previous):
        return hit

    def ordinal(value):
        return struct.unpack(">Q", struct.pack(">d", value))[0]

    def amount(bits):
        return struct.unpack(">d", struct.pack(">Q", bits))[0]

    # Expand locally before bisecting so a second solution across a trough
    # is less likely to pull the search away from the branch we reached.
    floor = ordinal(lower)
    upper = ordinal(previous)
    stride = 1
    while upper > floor:
        probe = max(floor, upper - stride)
        if not matches(amount(probe)):
            while upper - probe > 1:
                mid = (probe + upper) // 2
                if matches(amount(mid)):
                    upper = mid
                else:
                    probe = mid
            break
        upper = probe
        stride *= 4
    return amount(upper)


def _float_guess(tax_input: TaxReturnInput, var: str, target: float) -> float:
    """Return the float solver's start: the input's value, or a guess from the target."""
    natural_values = _natural_values(tax_input)
    current_val = natural_values.get(var, 0)
    if current_val == 0:
        natural_var = var
        # Reverse lookup attempt
        for nat, nodes in NATURAL_TO_NODES.items():
            if var in nodes:
                natural_var = nat
                break
        current_val = natural_values.get(natural_var, 0)
    min_guess = 50000
    tax_estimate = max(target * 5, min_guess) if target > 0 else min_guess
    if current_val > 0:
        return max(current_val, tax_estimate)
    return tax_estimate
