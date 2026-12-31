"""Explicit state-specific facts, required facts, and reported conventions.

Pass facts a state's return needs with ``state_facts=``: one model, or a tuple
of models for distinct states, such as
``state_facts=tenforty.state_facts.OH(spouses_both_have_qualifying_income=True)``.
A field left ``None`` is not supplied; an explicit ``False`` is.

Facts never change which backend computes a return. A supplied fact applies to
the rows of its state whose filing status the field declares; it must apply to
at least one row, must exist in the year of every row of its state, and must be
honoured by the engine of every row it applies to. A *required* fact must be
supplied for every row whose engine, state, year and status need it. All of
this is checked before any return is computed, under every ``on_error``.

``available(state, year)`` lists the facts for a return. Conventions without a
supplyable input are reported per return in
``InterpretedTaxReturn.assumptions`` (from an internal convention inventory), and
``DEFAULT_INVENTORY`` records which kind of default each one is.
"""

from __future__ import annotations

import json
import math
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, replace
from fractions import Fraction
from functools import cache
from typing import TYPE_CHECKING, ClassVar, Literal

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    FiniteFloat,
    TypeAdapter,
    create_model,
    field_validator,
)

from .form_declarations_generated import DECLARATIONS_BY_YEAR
from .form_manifest import FORMS_DIR, concept_fields, jurisdiction_form, manifest_for
from .graph_scope import NO_INCOME_TAX_STATES, graph_state_in_scope
from .guidance import public_text
from .models import (
    Assumption,
    OTSFilingStatus,
    OTSState,
    OTSYear,
    UnsupportedInputError,
    canonical_json,
)

_PUBLIC_NAMES = [
    "DEFAULT_INVENTORY",
    "Assumption",
    "Convention",
    "DefaultDecision",
    "FactDescriptor",
    "RequiredCondition",
    "StateFacts",
    "available",
    "registered_descriptors",
    "wired_fact_lowerings",
]

Engine = Literal["ots", "graph"]


class StateFacts(BaseModel):
    """Base for the per-state fact models. Only registered models are accepted."""

    model_config = ConfigDict(frozen=True, extra="forbid", strict=True)

    state: ClassVar[str]

    def supplied(self) -> dict[str, object]:
        """Return the fields the caller set, ``False`` included, ``None`` excluded."""
        return {name: value for name, value in self if value is not None}

    def to_json(self) -> str | None:
        """Canonical JSON of the supplied fields with the state, or None if none."""
        supplied = self.supplied()
        if not supplied:
            return None
        return canonical_json({"state": self.state, **supplied})


if TYPE_CHECKING:
    from .state_facts_generated import MD as MD
    from .state_facts_generated import ME as ME
    from .state_facts_generated import MS as MS
    from .state_facts_generated import NC as NC
    from .state_facts_generated import OH as OH


def _declared_state_facts() -> dict[tuple[str, str], list[tuple[int, dict]]]:
    fields: dict[tuple[str, str], list[tuple[int, dict]]] = {}
    for year, declaration in sorted(DECLARATIONS_BY_YEAR.items()):
        for state, form in declaration["forms"].items():
            for fact in form["state_facts"]:
                fields.setdefault((state, fact["field"]), []).append((year, fact))
    return fields


_DECLARED_FACTS = _declared_state_facts()
_VALUE_TYPES = {
    "Dollars": ("number", FiniteFloat),
    "Count": ("integer", int),
    "Bool": ("boolean", bool),
}


def _whole_dollar_entry(value: float | None) -> float | None:
    if value is not None and not value.is_integer():
        raise ValueError("AGI inputs must be whole dollars")
    return value


_PREPARATION = {
    ("AZ", "itemized_deductions"): (
        "Use the federal Schedule A total if no Arizona adjustment applies. Otherwise start with that total on Arizona "
        "Form 140 Schedule A line 11. Add line 9 and subtract line 10 for medical expenses, mortgage credits, "
        "charitable credits and deductions related to exempt income. Use line 15, at least zero, on Form 140 line 43."
    ),
    ("MD", "itemized_deductions"): (
        "On Form 502 page 2 start with federal Schedule A line 17. Subtract the state and local income taxes included "
        "in that deduction as determined under Instruction 14. For 2025 do not subtract the line 17c phaseout yourself."
    ),
    ("IA", "textbooks"): (
        "Enter qualifying expenses paid, before calculating the credit. Check IA 1040 line 9 instructions for eligible K-12 "
        "schooling and exclude purchases paid from a Students First Education Savings Account."
    ),
    ("VA", "itemized_deductions"): (
        "Start with the federal Schedule A entries, not its total. On Virginia Schedule A use the 10% medical expense floor "
        "and the actual eligible real and personal property taxes on lines 5b and 5c, without the federal state and local tax (SALT) cap. "
        "The cap matters for general sales tax instead of income tax on line 5a, or for income tax on that line when the limited itemized deduction worksheet applies. "
        "For 2024 the cap is $10,000 ($5,000 married filing separately). For 2025 apply the federal cap on line 5a, "
        "generally $40,000 ($20,000 married filing separately), reduced at high modified AGI. "
        "Total the allowed deductions on line 17. On line 18 remove state and local income taxes, including Virginia tax, "
        "but not general sales tax. Follow the foreign income tax instructions if relevant. "
        "If limited, use the worksheet for line 17 and its Part B line 15 for line 18. Enter line 17 minus line 18. "
        "See Virginia Schedule A instructions, 2024 and 2025, pp. 1-2, lines 4-5 and 17-19."
    ),
    ("GA", "low_credit_joint_limit"): (
        "For separate returns, complete the 2025 IT-511 Low Income Credit Worksheet (pp. 17, 35) as if filing jointly. "
        "Use both spouses' combined federal AGI, both spouses and qualifying children, and the extra count for each eligible senior. "
        "Multiply the count by the worksheet rate for that income. Enter the available joint credit, zero if joint AGI is at least $20,000."
    ),
    (
        "GA",
        "filer_earned_income",
    ): "Use the filer's wages and net self-employment earnings before the exclusion. Leave out the spouse's amounts. See IT-511 p. 48.",
    ("GA", "filer_investment_income"): (
        "Include taxable interest other than direct federal obligations, Georgia-taxable municipal interest, dividends, "
        "taxable IRA and pension amounts, net gains and rental income attributable to the filer. Exclude Social Security. See IT-511 p. 48."
    ),
    (
        "GA",
        "taxable_exempt_interest",
    ): "Use the part of tax_exempt_interest from other states and their local governments. Leave out exempt Georgia obligations.",
    ("IA", "partner_taxable"): (
        "On the other spouse's IA 1040 add line 2 (federal taxable income, retaining a negative result before the federal zero floor) "
        "and line 3 (net Iowa modifications from Schedule 1 line 21). See the 2025 expanded instructions, pp. 9-10."
    ),
    ("IA", "partner_income"): (
        "On Iowa worksheet 41-145 add the spouse's lines 1a through 1f. Start with their Iowa taxable income, "
        "restore the federal standard or itemized deduction (by default up to nonnegative federal AGI), then add the federal personal exemption "
        "(including the enhanced senior deduction on line 1f) and QBI deductions, Iowa NOL carryover and taxable lump-sum distributions listed there. Do not restore excluded pensions."
    ),
    ("IA", "eligible_pension"): (
        "Check each recipient separately. Use the taxable portion of qualifying plans on Iowa Schedule 1 line 7. "
        "Check age 55 by December 31, disability or survivor eligibility. Leave out nonqualified annuities and nonqualified deferred compensation. "
        "See the 2025 expanded instructions, pp. 67-68."
    ),
    (
        "IA",
        "municipal",
    ): "From tax_exempt_interest count interest on other states' obligations taxable in Iowa. Exclude Iowa-exempt bonds.",
    (
        "IA",
        "treasury",
    ): "Use only the part of taxable_interest from qualifying direct US obligations, not bank interest.",
}


def _field_description(state, name, fact):
    description = public_text(fact["description"])
    extra = _PREPARATION.get((state, name))
    return f"{description.rstrip('.')}. {extra}" if extra else description


def _fact_model(state: str, facts: dict[str, dict]) -> type[StateFacts]:
    fields = {}
    whole = []
    for name, fact in facts.items():
        _, annotation = _VALUE_TYPES[fact["unit"]]
        constraints = {}
        if fact["whole_dollars"]:
            constraints["multiple_of"] = 1
            whole.append(name)
        if fact["unit"] == "Count" or fact.get("nonnegative_public_amount"):
            constraints["ge"] = 0
        fields[name] = (
            annotation | None,
            Field(
                default=None,
                description=_field_description(state, name, fact),
                **constraints,
            ),
        )
    validators = (
        {"_require_whole_dollars": field_validator(*whole)(_whole_dollar_entry)}
        if whole
        else {}
    )
    model = create_model(
        state,
        __base__=StateFacts,
        __doc__=f"State inputs for {state}. Check tf.guide(year, '{state}') for requirements.\n\n"
        + "\n".join(
            f"{k}: {_field_description(state, k, v)}" for k, v in facts.items()
        ),
        __module__=__name__,
        __validators__=validators,
        **fields,
    )
    model.state = state
    return model


def _generated_models() -> dict[str, type[StateFacts]]:
    by_state: dict[str, dict[str, dict]] = {}
    for (state, name), rows in _DECLARED_FACTS.items():
        by_state.setdefault(state, {})[name] = rows[-1][1]
    return {state: _fact_model(state, facts) for state, facts in by_state.items()}


MODELS: dict[str, type[StateFacts]] = _generated_models()
globals().update(MODELS)

__all__ = sorted([*MODELS, *_PUBLIC_NAMES])


def __dir__() -> list[str]:
    return list(__all__)


@dataclass(frozen=True)
class RequiredCondition:
    """A condition that makes a prepared fact mandatory on an engine."""

    id: str
    description: str
    engine: Engine
    unless_federal_standard: bool


@dataclass(frozen=True)
class FactDescriptor:
    """What a fact is, where it applies, and which engines honour or need it.

    ``honoured_by`` is capability, not installation. ``supported_values`` says,
    per honouring engine, which values it computes today: None for every valid
    value, a tuple for only those (``pending`` names the work for the rest).
    It comes from the same registry the preflight check uses. ``required_by``
    lists the engines that refuse an applicable return when the fact is not
    supplied, restricted to ``required_statuses`` when specified. ``baselines``
    lists silent documented defaults by status; they are not assumptions.
    ``convention`` is the id of the convention used when it is
    absent, or None when there is none (a required fact has none).
    """

    state: str
    name: str
    value_type: str
    constraints: tuple[tuple[str, object], ...]
    statuses: tuple[str, ...]
    years: tuple[int, ...]
    convention: str | None
    honoured_by: tuple[Engine, ...]
    required_by: tuple[Engine, ...]
    description: str
    source: str
    supported_values: tuple[tuple[Engine, tuple[object, ...] | None], ...] = ()
    pending: str | None = None
    required_statuses: tuple[str, ...] | None = None
    baselines: tuple[tuple[str, object], ...] = ()
    required_when: tuple[RequiredCondition, ...] = ()

    @property
    def input_path(self) -> str:
        """The public path that supplies this fact."""
        return f"state_facts.{self.state}.{self.name}"

    def computes(self, engine: Engine | None, value: object) -> bool:
        """Whether this engine computes the fact at this value today."""
        for supported_engine, values in self.supported_values:
            if supported_engine == engine:
                return values is None or value in values
        return False

    def engines_computing(self, value: object) -> tuple[Engine, ...]:
        """Return the engines that compute the fact at this value today."""
        return tuple(e for e, _ in self.supported_values if self.computes(e, value))


def _manifest_descriptor(
    state: str, name: str, rows: list[tuple[int, dict]]
) -> FactDescriptor:
    fact = rows[-1][1]
    policies = fact["policies"]
    statuses = tuple(
        dict.fromkeys(policy["status"] for _, row in rows for policy in row["policies"])
    )
    required = tuple(
        policy["status"] for policy in policies if policy["absence"] == "required"
    )
    constraints = ()
    if fact["unit"] == "Dollars":
        constraints = (("finite", True),)
        if fact.get("nonnegative_public_amount"):
            constraints += (("ge", 0),)
        if fact["whole_dollars"]:
            constraints += (("multiple_of", 1),)
    elif fact["unit"] == "Count":
        constraints = (("ge", 0),)
    return FactDescriptor(
        state=state,
        name=name,
        value_type=_VALUE_TYPES[fact["unit"]][0],
        constraints=constraints,
        statuses=statuses,
        years=tuple(year for year, _ in rows),
        convention=None,
        honoured_by=("graph",),
        required_by=("graph",) if required else (),
        description=_field_description(state, name, fact),
        source=public_text(fact["source"]),
        required_statuses=None if required == statuses else required,
        required_when=tuple(
            RequiredCondition(
                condition["id"],
                public_text(condition["description"]),
                "graph",
                condition["unless_standard"],
            )
            for condition in fact.get("required_when", ())
        ),
        baselines=tuple(
            (policy["status"], policy["value"])
            for policy in policies
            if policy["absence"] == "silent_baseline"
        ),
    )


_DESCRIPTORS: tuple[FactDescriptor, ...] = (
    *(
        _manifest_descriptor(state, name, rows)
        for (state, name), rows in _DECLARED_FACTS.items()
    ),
)


def wired_fact_lowerings() -> dict[
    tuple[str, str], tuple[frozenset | None, str | None]
]:
    """Graph fact lowerings: the values each computes (None: all) and why not."""
    try:
        from .backends.graph import (
            FACT_LOWERING_PENDING,
            FACT_LOWERING_VALUES,
            FACT_LOWERINGS,
        )
    except ImportError:
        return {}
    return {
        key: (FACT_LOWERING_VALUES.get(key), FACT_LOWERING_PENDING.get(key))
        for key in FACT_LOWERINGS
    } | dict.fromkeys(_DECLARED_FACTS, (None, None))


def _with_support(
    descriptor: FactDescriptor,
    wired: dict[tuple[str, str], tuple[frozenset | None, str | None]],
) -> FactDescriptor:
    supported: list[tuple[Engine, tuple[object, ...] | None]] = []
    pending = None
    for engine in descriptor.honoured_by:
        if engine == "ots":
            supported.append(("ots", None))
            continue
        values, reason = wired.get((descriptor.state, descriptor.name), ((), None))
        pending = pending or reason
        supported.append(
            ("graph", None if values is None else tuple(sorted(values, key=repr)))
        )
    return replace(descriptor, supported_values=tuple(supported), pending=pending)


def registered_descriptors() -> tuple[FactDescriptor, ...]:
    """Every fact descriptor, in (state, name) order, with current support."""
    wired = wired_fact_lowerings()
    return tuple(
        _with_support(descriptor, wired)
        for descriptor in sorted(_DESCRIPTORS, key=lambda d: (d.state, d.name))
    )


_STATE = TypeAdapter(OTSState)
_YEAR = TypeAdapter(OTSYear)


def available(state: str, year: int) -> tuple[FactDescriptor, ...]:
    """List the facts a return for this state and year can take, by name.

    Static: nothing is computed. An unknown state or year raises ValueError as
    the return inputs do; a known return without facts gives ().
    """
    state_value = _STATE.validate_python(state).value
    if year == 2026:
        return ()
    year_value = _YEAR.validate_python(year).value
    wired = wired_fact_lowerings()
    return tuple(
        _with_support(_descriptor(descriptor.state, descriptor.name, year_value), wired)
        for descriptor in sorted(_DESCRIPTORS, key=lambda d: d.name)
        if descriptor.state == state_value and year_value in descriptor.years
    )


@dataclass(frozen=True)
class Convention:
    """A shipped convention without a supplyable input, reported where used.

    ``engines`` are the engines whose lowering makes it. ``future_input`` names
    the work that will replace it; it is not an accepted input today.
    """

    id: str
    state: str | None
    statuses: tuple[str, ...]
    years: tuple[int, ...]
    engines: tuple[Engine, ...]
    value: bool | int | float | str | None
    text: str
    input_path: str | None
    future_input: str | None
    unless_supplied: tuple[str, ...] = ()
    """Inputs whose presence makes the convention unnecessary: none is made."""

    def record(self) -> Assumption:
        """Return the assumption record this convention reports."""
        return Assumption(
            id=self.id,
            state=self.state,
            input_path=self.input_path,
            value=self.value,
            text=self.text,
        )


NY_CITY_TAX_ID = "ny.it201.city_resident_tax_not_included"
MI_CITY_TAX_ID = "mi.city_income_tax_not_included"

WA_CAPITAL_GAINS_EXCISE_FIRST_YEAR = 2022
WA_CAPITAL_GAINS_EXCISE_ASSUMPTION = Assumption(
    id="wa.capital_gains_excise_tax_not_included",
    state="WA",
    input_path=None,
    value="not_included",
    text=(
        "Washington's separate excise tax on certain long-term capital gains "
        "is outside this estimate. State and combined tax totals exclude it. "
        "Federal long-term capital gains alone do not establish Washington "
        "liability, which depends on state allocation, exemptions and deductions."
    ),
)

_CONVENTIONS: tuple[Convention, ...] = (
    Convention(
        id="ma.form_1.line_11.one_earner",
        state="MA",
        statuses=("Married/Joint",),
        years=(2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025),
        engines=("ots", "graph"),
        value="all_wages_to_filer",
        text=(
            "Massachusetts Form 1 line 11 (Social Security, Medicare and "
            "self-employment tax paid, up to $2,000 per person) is figured on one "
            "line, as if one spouse paid it all: w2_income and "
            "self_employment_income are household totals that do not say whose "
            "they are. Social Security and Medicare are estimated from w2_income "
            "(federal wages, W-2 box 1) and, with the household's self-employment "
            "tax, capped at $2,000. Where both spouses paid, each spouse's own "
            "line can reach $2,000, so the deduction can be understated and "
            "Massachusetts tax overstated. Box 1 can also differ from the "
            "Social Security and Medicare wages (boxes 3 and 5) the contributions "
            "are paid on, which moves the estimate either way. On the graph "
            "backend for 2024 and 2025, filer_self_employment_income and "
            "spouse_self_employment_income, with each spouse's covered wages, "
            "figure each spouse's line instead."
        ),
        input_path=None,
        future_input="tenforty-r6ap",
        unless_supplied=("filer_self_employment_income",),
    ),
    Convention(
        id=NY_CITY_TAX_ID,
        state="NY",
        statuses=(
            "Single",
            "Married/Joint",
            "Married/Sep",
            "Head_of_House",
            "Widow(er)",
        ),
        years=(2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025),
        engines=("ots",),
        value="not_included",
        text=(
            "New York state_total_tax is New York State tax only (Form IT-201 "
            "line 46). New York City and Yonkers resident income taxes (lines "
            "47-58) are not computed or included: the return is figured as if "
            "the filer lived outside both cities. A full-year New York City "
            "resident owes city tax of about 3.1% to 3.9% of New York taxable "
            "income on top of it (rates 3.078% to 3.876%); a Yonkers resident "
            "owes a surcharge on the State tax (16.75% of it for 2024 and 2025)."
        ),
        input_path=None,
        future_input="tenforty-s48h.96",
    ),
)

LEGACY_ITEMIZED_ID = "federal.itemized_deductions.legacy_amt"
FEDERAL_MEDICARE_WAGES_ID = "federal.form_8959.line_1.w2_box_1_used_as_box_5"
FEDERAL_MEDICARE_WAGES_YEARS: tuple[int, ...] = (2024, 2025)
FEDERAL_MEDICARE_WAGES_ASSUMPTION = Assumption(
    id=FEDERAL_MEDICARE_WAGES_ID,
    state=None,
    input_path=None,
    value="w2_box_1",
    text=(
        "For Additional Medicare Tax (Form 8959), tenforty assumes W-2 box 5 "
        "equals box 1. If they differ, this estimate may be off. Keep "
        "w2_income at box 1."
    ),
)
CTC_QUALIFYING_CHILDREN_ID = (
    "federal.schedule_8812.line_4.all_dependents_qualifying_children"
)
_CTC_QUALIFYING_CHILDREN_YEARS: tuple[int, ...] = (2023, 2024, 2025)
_CTC_QUALIFYING_CHILDREN_TEXT = (
    "num_ctc_dependents was not supplied, so all num_dependents are treated "
    "as qualifying children for the federal child tax credit (Schedule 8812 "
    "line 4) and state child deductions or credits that follow it, rather than "
    "other dependents (line 6). Pass num_ctc_dependents explicitly (including 0 "
    "if none are qualifying children under 17)."
)


def federal_medicare_wages_assumption(
    row: FactRow,
    inputs: Mapping[str, object],
) -> Assumption | None:
    """Report when W-2 box 1 wages are taken as box 5 Medicare wages for Form 8959.

    The graph declares this record in its manifest's federal.reported_when.
    """
    if row.engine == "graph" or row.year not in FEDERAL_MEDICARE_WAGES_YEARS:
        return None
    w2_income = inputs.get("w2_income")
    if (
        not isinstance(w2_income, (int, float))
        or isinstance(w2_income, bool)
        or w2_income <= 0
    ):
        return None
    return FEDERAL_MEDICARE_WAGES_ASSUMPTION


JOINT_SCHEDULE_SE_ID = "federal.schedule_se.joint_one_schedule_se"
SCHEDULE_SE_NET_EARNINGS_RATE = Fraction(9235, 10_000)
"""Schedule SE line 4a: net profit times 92.35%."""
SCHEDULE_SE_MINIMUM_NET_EARNINGS = 400
"""Schedule SE line 4c: below $400 of net earnings there is no self-employment tax."""


@cache
def social_security_wage_base(year: int) -> int | None:
    """Schedule SE line 7 for ``year``, read from the year's Schedule SE graph."""
    path = FORMS_DIR / f"us_schedule_se_{year}.json"
    if not path.is_file():
        return None
    nodes = json.loads(path.read_text(encoding="utf-8"))["nodes"].values()
    (literal,) = [node for node in nodes if node.get("name") == "L6_ss_wage_base"]
    value = literal["op"]["value"]
    return int(Fraction(int(value["n"]), int(value["d"])))


def _decimal_amount(inputs: Mapping[str, object], name: str) -> Fraction:
    """Return the amount as the decimal the caller wrote, without binary float noise."""
    amount = inputs.get(name)
    if not isinstance(amount, (int, float)) or isinstance(amount, bool):
        return Fraction(0)
    if isinstance(amount, float) and not math.isfinite(amount):
        return Fraction(0)
    return Fraction(str(amount))


SE_SPLIT_YEARS: tuple[int, ...] = (2024, 2025)
_SE_SPLIT_INPUTS_TEXT = (
    "filer_self_employment_income and spouse_self_employment_income, with "
    "filer_social_security_wages and spouse_social_security_wages when the "
    "return has wages"
)


def _joint_schedule_se_remedy(row: FactRow) -> str:
    """Name the per-spouse inputs that figure a Schedule SE for each spouse."""
    if row.year not in SE_SPLIT_YEARS and row.year != 2026:
        return (
            " tenforty has no per-spouse inputs for this year: the graph backend "
            f"takes {_SE_SPLIT_INPUTS_TEXT}, for 2024-2025."
        )
    if row.engine == "graph":
        return (
            f" To figure a Schedule SE for each spouse, pass {_SE_SPLIT_INPUTS_TEXT}."
        )
    return (
        " OTS figures one Schedule SE. To figure one for each spouse, use "
        f"backend='graph' and pass {_SE_SPLIT_INPUTS_TEXT}."
    )


def joint_schedule_se_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Report the one Schedule SE a Married/Joint return files for the household.

    ``self_employment_income`` and ``w2_income`` are household totals, so
    Schedule SE is figured once: all net profit as one spouse's, all wages as
    the other spouse's (line 8a is 0). The record appears when the net earnings
    (line 4a) reach the $400 of line 4c, because from there a different split
    between spouses can change the tax: a share under $400 owes nothing, and a
    business loss of one spouse does not reduce the other's earnings. Below
    $400 no split into two profits owes self-employment tax. Amounts are read
    as the decimals the caller wrote (dollars and cents), and net earnings are
    92.35% of the profit exactly, unrounded. The $400 test also takes the
    engines' floating-point product, so a rounding at the stop cannot leave a
    taxed return silent; the wage-base comparisons are exact, so wages plus net
    earnings equal to the base add no clause and one cent more does. Two
    clauses are
    added only where the inputs make them possible: understated when the net
    earnings exceed one wage base (line 7, each spouse has their own), and
    overstated when wages plus net earnings exceed it (the self-employed
    spouse's wages fill lines 8a and 9 first).
    """
    if row.status != OTSFilingStatus.MARRIED_JOINT.value:
        return None
    if inputs.get("filer_self_employment_income") is not None:
        return None
    net_profit = _decimal_amount(inputs, "self_employment_income")
    net_earnings = net_profit * SCHEDULE_SE_NET_EARNINGS_RATE
    engine_net_earnings = float(net_profit) * float(SCHEDULE_SE_NET_EARNINGS_RATE)
    if net_profit <= 0 or max(net_earnings, Fraction(engine_net_earnings)) < (
        SCHEDULE_SE_MINIMUM_NET_EARNINGS
    ):
        return None
    # 2026 Schedule SE line 7. The projection ships the combined graph.
    wage_base = 184_500 if row.year == 2026 else social_security_wage_base(row.year)
    if wage_base is None:
        return None
    wages = max(Fraction(0), _decimal_amount(inputs, "w2_income"))
    text = (
        "On a Married/Joint return tenforty computes one Schedule SE for the "
        "household: all self_employment_income is treated as one spouse's net "
        "profit and all w2_income as the other spouse's wages, so no wages "
        "reduce the self-employed spouse's social security wage base (Schedule "
        "SE line 8a is 0)."
    )
    if net_earnings > wage_base:
        text += (
            " If both spouses had self-employment income, federal_total_tax can "
            f"be understated: each spouse has their own ${wage_base:,} wage base "
            "(line 7), and these net earnings (line 4a) are over one base."
        )
    if wages > 0 and wages + net_earnings > wage_base:
        text += (
            " If the self-employed spouse earned some of the wages, "
            "federal_total_tax can be overstated: those wages use up that "
            "spouse's wage base first (lines 8a and 9)."
        )
    text += (
        " federal_total_tax can be overstated if one spouse's net earnings are "
        "positive but under $400, which owe no self-employment tax (line 4c), "
        "and understated "
        "if one spouse's business had a loss, since each spouse's Schedule SE "
        "counts only their own business."
    )
    text += _joint_schedule_se_remedy(row)
    return Assumption(
        id=JOINT_SCHEDULE_SE_ID,
        state=None,
        input_path=None,
        value="one_spouse",
        text=text,
    )


SPOUSE_ELIGIBILITY_ID = "federal.form_1040.line_12e.spouse_eligibility"


def spouse_eligibility_assumption(
    row: FactRow, inputs: Mapping[str, object], itemizes: bool | None
) -> Assumption | None:
    """Report the spouse conditions only when the standard deduction uses a box."""
    if (
        row.year not in (2024, 2025)
        or row.status != "Married/Sep"
        or itemizes is not False
    ):
        return None
    for field in ("spouse_65_or_older", "spouse_blind"):
        if inputs.get(field):
            return Assumption(
                id=SPOUSE_ELIGIBILITY_ID,
                state=None,
                input_path=field,
                value="estimate",
                text="The extra standard deduction for the spouse assumes the spouse had no gross income, is not filing a return and cannot be claimed as a dependent.",
            )
    return None


QBI_LOSS_CARRYFORWARD_ID = "federal.form_8995.qbi_loss_carryforward_not_tracked"


def qbi_loss_carryforward_assumption(
    row: FactRow, inputs: Mapping[str, object], net_qbi: float | None
) -> Assumption | None:
    """Report a qualified business net loss whose carryforward is not tracked.

    For one Schedule C the sign is known from profit alone. A loss incurs
    no SE tax and deducting half the SE tax on a profit cannot turn it
    into a loss. Split returns need the net after both deductions.
    """
    if row.year not in (2024, 2025):
        return None
    if inputs.get("filer_self_employment_income") is None:
        if _decimal_amount(inputs, "self_employment_income") >= 0:
            return None
        return Assumption(
            id=QBI_LOSS_CARRYFORWARD_ID,
            state=None,
            input_path=None,
            value="not_tracked",
            text="The return has a net QBI loss. This estimate does not track the Form 8995 loss carryforward.",
        )
    if net_qbi is None or net_qbi >= 0:
        return None
    return Assumption(
        id=QBI_LOSS_CARRYFORWARD_ID,
        state=None,
        input_path=None,
        value="not_tracked",
        text=(
            "The spouses' businesses have a qualified business net loss: their "
            "profits less each spouse's deductible half of self-employment tax sum "
            "to less than zero (Form 8995 line 2), so the qualified business income "
            "deduction is 0 this year. The loss carries forward to next year (Form "
            "8995 line 16). tenforty does not track that carryforward, and "
            "omitting it can overstate a later year's deduction: a later year's "
            "qualified business income is reduced by it."
        ),
    )


def ctc_qualifying_children_assumption(
    row: FactRow,
    inputs: Mapping[str, object],
) -> Assumption | None:
    """Report when omitted num_ctc_dependents defaults to all dependents.

    The graph declares this record in its manifest's federal.reported_when.
    """
    if row.engine == "graph" or row.year not in _CTC_QUALIFYING_CHILDREN_YEARS:
        return None
    num_dependents = inputs.get("num_dependents")
    if (
        not isinstance(num_dependents, int)
        or isinstance(num_dependents, bool)
        or num_dependents <= 0
    ):
        return None
    if inputs.get("num_ctc_dependents") is not None:
        return None
    return Assumption(
        id=CTC_QUALIFYING_CHILDREN_ID,
        state=None,
        input_path="num_ctc_dependents",
        value="all_dependents",
        text=_CTC_QUALIFYING_CHILDREN_TEXT,
    )


_LEGACY_ITEMIZED_TEXT: dict[Engine, tuple[str, str]] = {
    "ots": (
        "added_back",
        (
            "The deprecated itemized_deductions does not say how much of it the AMT "
            "allows. OTS entered it as Schedule A line 6 'other taxes', which Form "
            "6251 line 2a adds back in full: none of it reduced AMTI. Pass "
            "federal_itemized with the amount the AMT allows."
        ),
    ),
    "graph": (
        "allowed",
        (
            "The deprecated itemized_deductions does not say how much of it the AMT "
            "allows. Graph entered it as Schedule A line 16 'other itemized "
            "deductions', which Form 6251 does not add back: all of it reduced "
            "AMTI. Pass federal_itemized with the amount the AMT allows."
        ),
    ),
}


def legacy_itemized_assumption(engine: Engine) -> Assumption:
    """Return the legacy aggregate's AMT convention, as this engine applied it.

    Reported only where it was applied: a nonzero itemized_deductions on a
    return whose Form 1040 used Schedule A. It is the approved compatibility
    exception for shipped behaviour (DEFAULT_INVENTORY), not a precedent, and
    it never stands in for a state amount a state requires.
    """
    value, text = _LEGACY_ITEMIZED_TEXT[engine]
    return Assumption(
        id=LEGACY_ITEMIZED_ID,
        state=None,
        input_path="federal_itemized.amt",
        value=value,
        text=text,
    )


PA_JOINT_CLASSES_ID = "pa.pa_40.joint_class_household_totals"
PA_CLASS_INPUTS: tuple[str, ...] = (
    "self_employment_income",
    "short_term_capital_gains",
    "long_term_capital_gains",
    "rental_income",
)
_PA_JOINT_CLASSES_YEARS: tuple[int, ...] = (2023, 2024, 2025)
_PA_JOINT_CLASSES_TEXT = (
    "Pennsylvania PA-40 lines 4 (business income), 5 (gains from the sale of "
    "property) and 6 (rents, royalties, patents and copyrights) are computed "
    "from household totals: self_employment_income, the capital gains and "
    "rental_income are not split by spouse, so on this joint return one "
    "spouse's loss in a class is netted against the other spouse's income in "
    "that class. PA does not allow that netting; it ignores one spouse's class "
    "loss against the other's income (PA-40 instructions). If the spouses' "
    "amounts in a class have opposite signs, PA tax is understated."
)
_PA_JOINT_CLASSES_SPLIT_TEXT = (
    "Pennsylvania PA-40 lines 5 (gains from the sale of property) and 6 "
    "(rents, royalties, patents and copyrights) are computed from household "
    "totals: the capital gains and rental_income are not split by spouse, so "
    "on this joint return one spouse's loss in a class is netted against the "
    "other spouse's income in that class. PA does not allow that netting; it "
    "ignores one spouse's class loss against the other's income (PA-40 "
    "instructions). If the spouses' amounts in a class have opposite signs, PA "
    "tax is understated. Line 4 (business income) is figured for each spouse "
    "from filer_self_employment_income and spouse_self_employment_income, so "
    "no business loss offsets the other spouse's business income."
)
PA_SPLIT_CLASS_INPUTS: tuple[str, ...] = (
    "short_term_capital_gains",
    "long_term_capital_gains",
    "rental_income",
)


def pa_joint_class_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the PA household-totals convention where an engine applied it.

    It applies to a PA Married/Joint return with a nonzero business,
    capital-gain or rental amount, on OTS and on the graph alike: both enter
    those on PA-40 lines 4, 5 and 6 as household totals. With self-employment
    income split by spouse, line 4 is figured per spouse, so only the gain
    and rental classes can bring the record, and its text says so.
    """
    split = inputs.get("filer_self_employment_income") is not None
    classes = PA_SPLIT_CLASS_INPUTS if split else PA_CLASS_INPUTS
    if not (
        row.state == "PA"
        and row.status == "Married/Joint"
        and row.year in _PA_JOINT_CLASSES_YEARS
        and any(inputs.get(name) for name in classes)
    ):
        return None
    return Assumption(
        id=PA_JOINT_CLASSES_ID,
        state="PA",
        input_path=None,
        value="household_totals",
        text=_PA_JOINT_CLASSES_SPLIT_TEXT if split else _PA_JOINT_CLASSES_TEXT,
    )


PA_FEDERAL_WAGES_ID = "pa.pa_40.line_1a.federal_wages"
_PA_FEDERAL_WAGES_TEXT = (
    "PA-40 line 1a compensation is taken as w2_income, federal W-2 box 1. "
    "Pennsylvania also taxes employee elective deferrals to 401(k), 403(b) and "
    "similar plans, which box 1 leaves out; W-2 box 16 usually shows PA "
    "compensation (PA-40 IN, Line 1a). With such deferrals, PA tax is "
    "understated. "
)
_PA_FEDERAL_WAGES_OTS_REMEDY = (
    "OTS cannot take box 16; backend='graph' takes it as "
    "state_facts.PA(state_wages=...)."
)
PA_FEDERAL_GAINS_ID = "pa.pa_40.line_5.federal_gains"
_PA_FEDERAL_GAINS_TEXT = (
    "PA-40 line 5 takes short_term_capital_gains plus long_term_capital_gains "
    "as given. Not adjusted: a federal capital loss carryover, which PA does "
    "not allow; capital gain distributions, which PA taxes as dividends on "
    "line 3; and differences between PA and federal basis (PA-40 IN, Line 5 "
    "and PA Schedule D)."
)
PA_MARRIED_TABLE_ID = "pa.schedule_sp.married_table"
_PA_MARRIED_TABLE_TEXT = (
    "Schedule SP Tax Forgiveness uses the married Eligibility Income Table 2 "
    "with both spouses' eligibility income. A filer separated under a written "
    "agreement, or who lived apart from the spouse for all of the last six "
    "months of the year, uses Table 1 with only their own income instead "
    "(Schedule SP Section I oval 2), which can change the credit. Pass "
    "state_facts.PA(separated_from_spouse=...)."
)
PA_DEPENDENTS_ARE_CHILDREN_ID = "pa.schedule_sp.dependents_are_children"


def pa_line_assumptions(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the PA readings of federal wages, gains and the SP table.

    Wages and gains apply on OTS and the graph alike: both enter w2_income on
    PA-40 line 1a and the federal gains on line 5. The graph reports the wage
    reading only while state_facts.PA.state_wages is absent.
    The married-table reading is the graph's, on a Married/Sep return that
    supplies spouse_eligibility_income, which the graph requires exactly where
    the filer's own income allows forgiveness, without separated_from_spouse.
    """
    if not (row.state == "PA" and row.engine and row.year in _PA_JOINT_CLASSES_YEARS):
        return ()
    records = []
    if row.engine == "ots" and inputs.get("w2_income"):
        records.append(
            Assumption(
                id=PA_FEDERAL_WAGES_ID,
                state="PA",
                input_path="state_facts.PA.state_wages",
                value="w2_box_1",
                text=_PA_FEDERAL_WAGES_TEXT + _PA_FEDERAL_WAGES_OTS_REMEDY,
            )
        )
    if inputs.get("short_term_capital_gains") or inputs.get("long_term_capital_gains"):
        records.append(
            Assumption(
                id=PA_FEDERAL_GAINS_ID,
                state="PA",
                input_path=None,
                value="federal_figures",
                text=_PA_FEDERAL_GAINS_TEXT,
            )
        )
    if (
        row.engine == "graph"
        and row.status == "Married/Sep"
        and supplied.get("spouse_eligibility_income") is not None
        and supplied.get("separated_from_spouse") is None
    ):
        records.append(
            Assumption(
                id=PA_MARRIED_TABLE_ID,
                state="PA",
                input_path="state_facts.PA.separated_from_spouse",
                value=False,
                text=_PA_MARRIED_TABLE_TEXT,
            )
        )
    return tuple(records)


NJ_AGE_65_ID = "nj.nj_1040.age_65_from_federal_flag"
NJ_AGE_INPUTS: tuple[str, ...] = ("filer_65_or_older", "spouse_65_or_older")
_NJ_AGE_65_YEARS: tuple[int, ...] = (2023, 2024, 2025)
_NJ_AGE_65_TEXT = (
    "New Jersey NJ-1040 line 7 gives $1,000 to a filer or spouse who was 65 or "
    "older on December 31 of the tax year (born in 1958 or earlier for 2023, "
    "1959 for 2024, 1960 for 2025). filer_65_or_older and spouse_65_or_older "
    "carry no birth date and are the federal flags, which the IRS also sets for "
    "a person born January 1 of the following year (1959 for 2023, 1960 for "
    "2024, 1961 for 2025). Each flag is taken as NJ age 65 by December 31, so "
    "for a filer or spouse born on that January 1 the NJ exemption is $1,000 "
    "too high."
)


def nj_age_65_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the NJ age convention where an age flag reached line 7.

    The filer's flag always reaches line 7; the spouse's only on a joint
    return, where both engines count it.
    """
    if not (
        row.state == "NJ"
        and row.engine in ("ots", "graph")
        and row.year in _NJ_AGE_65_YEARS
        and (
            inputs.get("filer_65_or_older")
            or (row.status == "Married/Joint" and inputs.get("spouse_65_or_older"))
        )
    ):
        return None
    return Assumption(
        id=NJ_AGE_65_ID,
        state="NJ",
        input_path=None,
        value="federal_flag",
        text=_NJ_AGE_65_TEXT,
    )


MA_FEDERAL_WAGES_ID = "ma.form_1.line_3.federal_wages"
_MA_FEDERAL_WAGES_TEXT = (
    "Massachusetts Form 1 line 3 wages are taken as w2_income, federal W-2 box 1. "
    "The instructions take line 3 from state wages, W-2 box 16: a Massachusetts "
    "state, city, town or county employee's pension contributions are excluded "
    "from box 1 but are Massachusetts wages (Form 1 instructions, Line 3). With "
    "such contributions, Massachusetts tax is understated by 5% of them. "
)
_MA_FEDERAL_WAGES_REMEDY: dict[Engine, str] = {
    "graph": "Pass state_facts.MA(state_wages=...) with W-2 box 16.",
    "ots": (
        "OTS cannot take box 16; backend='graph' takes it as "
        "state_facts.MA(state_wages=...) for 2024 and 2025."
    ),
}
MA_RENTAL_DEDUCTION_ID = "ma.form_1.line_14.rental_deduction_not_claimed"
_MA_RENTAL_DEDUCTION_TEXT = (
    "Massachusetts Form 1 line 14 deducts half the rent paid for a Massachusetts "
    "principal residence, up to a limit ($4,000, or $2,000 married filing "
    "separately, in 2024 and 2025). No input carried rent, so no rental deduction "
    "was taken. A renter's Massachusetts tax is overstated by up to 5% of the "
    "deduction ($200 at the limit). "
)
_MA_RENTAL_DEDUCTION_REMEDY: dict[Engine, str] = {
    "graph": "Pass state_facts.MA(rent_paid=...) with the rent paid, or 0.",
    "ots": (
        "OTS cannot take rent; backend='graph' takes it as "
        "state_facts.MA(rent_paid=...) for 2024 and 2025."
    ),
}
MA_CHARITABLE_ID = "ma.form_1.schedule_y_line_9c.not_claimed"
_MA_CHARITABLE_YEARS: tuple[int, ...] = (2024, 2025)
_MA_CHARITABLE_TEXT = (
    "Massachusetts Schedule Y line 9c deducts charitable contributions, the "
    "federal Schedule A line 14 amount without household goods or used clothing, "
    "whether or not the filer itemizes (Form 1 instructions, Schedule Y line 9c). "
    "The federal itemized inputs do not identify contributions, so no charitable "
    "deduction was taken, and Massachusetts tax is overstated by up to 5% of the "
    "contributions. "
)
_MA_CHARITABLE_REMEDY: dict[Engine, str] = {
    "graph": "Pass state_facts.MA(charitable_deduction=...) with line 9c, or 0.",
    "ots": (
        "OTS cannot take it; backend='graph' takes it as "
        "state_facts.MA(charitable_deduction=...)."
    ),
}
MA_US_INTEREST_ID = "ma.schedule_b.line_6a.us_obligation_interest_taxed"
_MA_US_INTEREST_YEARS: tuple[int, ...] = (2024, 2025)
_MA_US_INTEREST_TEXT = (
    "Massachusetts Schedule B line 6a excludes interest on U.S. obligations "
    "(Treasury bills, notes and bonds, U.S. savings bonds), which federal "
    "taxable_interest includes. No input separates it, so all of "
    "taxable_interest was taxed as Massachusetts 5.0% interest income: "
    "Massachusetts tax is overstated by 5% of any U.S. obligation interest, and "
    "No Tax Status and the Limited Income Credit see it as income "
    "(tenforty-s48h.91). There is no input for it yet."
)
_FEDERAL_ITEMIZED_INPUTS: tuple[str, ...] = (
    "federal_itemized",
    "itemized_deductions",
    "state_and_local_taxes",
)


def _federal_itemized_amount(value: object) -> bool:
    if isinstance(value, Mapping):
        return bool(value.get("regular_tax") or value.get("amt"))
    return bool(value)


def ma_line_assumptions(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the MA readings of wages, rent and charitable contributions.

    OTS takes none of the three facts, so it reports each wherever it applies;
    the graph reports each only while its state fact is absent. Wages apply to
    a return with w2_income; rent to every return; charitable contributions to
    a 2024 or 2025 return with a federal itemized amount. Interest on U.S.
    obligations inside taxable_interest is taxed and reported on 2024 and 2025
    returns, where both engines read interest.
    """
    if not (row.state == "MA" and row.engine in ("ots", "graph")):
        return ()

    def absent(field: str) -> bool:
        return row.engine == "ots" or supplied.get(field) is None

    records = []
    if inputs.get("w2_income") and absent("state_wages"):
        records.append(
            Assumption(
                id=MA_FEDERAL_WAGES_ID,
                state="MA",
                input_path="state_facts.MA.state_wages",
                value="w2_box_1",
                text=_MA_FEDERAL_WAGES_TEXT + _MA_FEDERAL_WAGES_REMEDY[row.engine],
            )
        )
    if absent("rent_paid"):
        records.append(
            Assumption(
                id=MA_RENTAL_DEDUCTION_ID,
                state="MA",
                input_path="state_facts.MA.rent_paid",
                value=0,
                text=_MA_RENTAL_DEDUCTION_TEXT
                + _MA_RENTAL_DEDUCTION_REMEDY[row.engine],
            )
        )
    if (
        row.year in _MA_CHARITABLE_YEARS
        and any(
            _federal_itemized_amount(inputs.get(name))
            for name in _FEDERAL_ITEMIZED_INPUTS
        )
        and absent("charitable_deduction")
    ):
        records.append(
            Assumption(
                id=MA_CHARITABLE_ID,
                state="MA",
                input_path="state_facts.MA.charitable_deduction",
                value=0,
                text=_MA_CHARITABLE_TEXT + _MA_CHARITABLE_REMEDY[row.engine],
            )
        )
    if row.year in _MA_US_INTEREST_YEARS and inputs.get("taxable_interest"):
        records.append(
            Assumption(
                id=MA_US_INTEREST_ID,
                state="MA",
                input_path=None,
                value="taxed",
                text=_MA_US_INTEREST_TEXT,
            )
        )
    return tuple(records)


CA_US_INTEREST_ID = "ca.schedule_ca.line_2.us_obligation_interest_taxed"
_CA_YEARS: tuple[int, ...] = (2024, 2025)
_CA_US_INTEREST_TEXT = (
    "California Schedule CA (540) Part I line 2 subtracts interest on U.S. "
    "obligations (U.S. savings bonds, Treasury bills, notes and bonds) in "
    "column B, which federal taxable_interest includes. No input separates it, "
    "so all of taxable_interest was taxed: California tax is overstated by the "
    "marginal rate (1% to 12.3%) on any such interest (tenforty-s48h.91). On "
    "the graph backend, include it in state_facts.CA(income_subtractions=...), "
    "the rest of Schedule CA column B; supplying that fact, 0 included, settles "
    "column B and ends this record."
)
CA_NET_OF_ENTERED_ID = "ca.schedule_ca.line_27.net_of_entered_amounts"


def _whole_dollars(value: object) -> int:
    """Round half up to whole dollars exactly as the graph engine does.

    The engine reads a float as its canonical shortest decimal and rounds that
    decimal half up, so nextafter(0.5, 0) (0.49999999999999994) is $0. The
    reading comes from the engine's own ingress when the graph extension is
    installed; otherwise from the shortest repr, the same decimal.
    """
    amount = float(value or 0)
    try:
        from .graphlib import graphlib as native
    except ImportError:
        return math.floor(Fraction(repr(amount)) + Fraction(1, 2))
    whole = native._exact_whole_dollars(amount)
    if whole is None:
        raise ValueError(f"{amount!r} has no whole-dollar reading")
    return whole


def _ca_own_schedule_ca_entries(
    inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[int, int]:
    """Return the Schedule CA Part I column B and C amounts tenforty enters.

    Column B: the exempt part of a positive schedule_1_income and any shortfall
    of state_wages below w2_income. Column C: taxable_exempt_interest and any
    excess of state_wages over w2_income.
    """
    other_income = max(_whole_dollars(inputs.get("schedule_1_income")), 0)
    exempt_other = max(
        other_income - _whole_dollars(supplied.get("taxable_other_income")), 0
    )
    wage_difference = 0
    if supplied.get("state_wages") is not None:
        wage_difference = _whole_dollars(supplied["state_wages"]) - _whole_dollars(
            inputs.get("w2_income")
        )
    column_b = exempt_other + max(-wage_difference, 0)
    column_c = _whole_dollars(supplied.get("taxable_exempt_interest")) + max(
        wage_difference, 0
    )
    return column_b, column_c


def _ca_net_of_entered_amounts(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> Assumption | None:
    """Report that a supplied column total was read net of tenforty's entries.

    Reported on a graph return when income_subtractions is supplied and
    tenforty's own column B entry is nonzero, or income_additions is supplied
    and its own column C entry is nonzero.
    """
    if row.engine != "graph":
        return None
    column_b, column_c = _ca_own_schedule_ca_entries(inputs, supplied)
    parts = []
    if supplied.get("income_subtractions") is not None and column_b:
        parts.append(
            f"column B: tenforty subtracted ${column_b:,} itself (the exempt part "
            "of schedule_1_income and any shortfall of state_wages below "
            "w2_income), and state_facts.CA.income_subtractions was read as the "
            "rest of column B"
        )
    if supplied.get("income_additions") is not None and column_c:
        parts.append(
            f"column C: tenforty added ${column_c:,} itself "
            "(taxable_exempt_interest and any excess of state_wages over "
            "w2_income), and state_facts.CA.income_additions was read as the rest "
            "of column C"
        )
    if not parts:
        return None
    return Assumption(
        id=CA_NET_OF_ENTERED_ID,
        state="CA",
        input_path=None,
        value="net_of_entered_amounts",
        text=(
            "Schedule CA (540) Part I line 27: "
            + "; ".join(parts)
            + ". If the supplied total already includes the amount tenforty "
            "entered, that amount is counted twice: take it out of the fact."
        ),
    )


CA_FEDERAL_WAGES_ID = "ca.schedule_ca.line_1.federal_wages"
_CA_FEDERAL_WAGES_TEXT = (
    "California wages are taken as w2_income, federal W-2 box 1, with no "
    "Schedule CA (540) line 1 adjustment. California taxes employer and pre-tax "
    "payroll health savings account contributions (W-2 box 12 code W), which "
    "box 1 leaves out and Schedule CA line 1h adds in column C; W-2 box 16 "
    "usually includes them. With such contributions, California tax is "
    "understated by the marginal rate on them. Pass "
    "state_facts.CA(state_wages=...) with W-2 box 16, all W-2s added; the "
    "graph backend takes it and OTS does not."
)
CA_AMT_ID = "ca.schedule_p.alternative_minimum_tax_not_computed"
_CA_AMT_TEXT = (
    "California's alternative minimum tax (Schedule P (540), Form 540 line 61) "
    "is not computed (tenforty-s48h.86) and was taken as 0. This return "
    "itemizes on California: property taxes and other itemized taxes are added "
    "back on Schedule P, so a large itemized amount can produce California AMT "
    "even without incentive stock options. If Schedule P line 26 gives a tax, "
    "pass state_facts.CA(alternative_minimum_tax=...) with it, or 0 to settle it."
)


# Form 540 booklet, line 18, "California Standard Deduction Chart for Most
# People" (2024 and 2025): single or married/RDP filing separately, and the
# other statuses. Line 18 takes the larger of this and Schedule CA line 29.
_CA_STANDARD_DEDUCTION: dict[int, tuple[int, int]] = {
    2024: (5_540, 11_080),
    2025: (5_706, 11_412),
}


def _ca_standard_deduction(row: FactRow) -> int:
    """Return Form 540 line 18's standard deduction for the return's status."""
    single, other = _CA_STANDARD_DEDUCTION[row.year]
    return single if row.status in ("Single", "Married/Sep") else other


def ca_line_assumptions(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the CA readings of wages, U.S. obligation interest and Schedule P.

    Both engines take w2_income (box 1) as California wages, the graph only
    while state_facts.CA.state_wages is absent, and both tax all of
    taxable_interest, on 2024-2025 returns, the graph only while
    state_facts.CA.income_subtractions is absent. The graph
    takes line 61 as 0 without state_facts.CA.alternative_minimum_tax, and
    reports that where the prepared itemized amount exceeds the standard
    deduction, so line 18 itemizes: the common way to owe California AMT
    without incentive stock options (which require the fact). A return on the
    standard deduction owes none from it: Schedule P line 1 adds back the
    standard deduction, and 7% of AMTI less the exemption stays below the
    line 31 regular tax.
    """
    if not (row.state == "CA" and row.year in _CA_YEARS and row.engine):
        return ()
    records = []
    if inputs.get("w2_income") and (
        row.engine == "ots" or supplied.get("state_wages") is None
    ):
        records.append(
            Assumption(
                id=CA_FEDERAL_WAGES_ID,
                state="CA",
                input_path="state_facts.CA.state_wages",
                value="w2_box_1",
                text=_CA_FEDERAL_WAGES_TEXT,
            )
        )
    if inputs.get("taxable_interest") and (
        row.engine == "ots" or supplied.get("income_subtractions") is None
    ):
        records.append(
            Assumption(
                id=CA_US_INTEREST_ID,
                state="CA",
                input_path=(
                    "state_facts.CA.income_subtractions"
                    if row.engine == "graph"
                    else None
                ),
                value="taxed",
                text=_CA_US_INTEREST_TEXT,
            )
        )
    net_of_entered = _ca_net_of_entered_amounts(row, inputs, supplied)
    if net_of_entered is not None:
        records.append(net_of_entered)
    if (
        row.engine == "graph"
        and supplied.get("alternative_minimum_tax") is None
        and _whole_dollars(supplied.get("itemized_deductions"))
        > _ca_standard_deduction(row)
    ):
        records.append(
            Assumption(
                id=CA_AMT_ID,
                state="CA",
                input_path="state_facts.CA.alternative_minimum_tax",
                value=0,
                text=_CA_AMT_TEXT,
            )
        )
    return tuple(records)


CA_RENTERS_CREDIT_ID = "ca.form_540.line_46.renters_credit_not_claimed"
_CA_RENTERS_CREDIT_AGI_LIMITS: dict[int, tuple[int, int]] = {
    2024: (52_421, 104_842),
    2025: (53_994, 107_988),
}
"""Nonrefundable Renter's Credit Qualification Record, question 2, by year:
single or married/RDP filing separately, and every other status."""


def ca_ots_reported_lines(
    row: FactRow, state_adjusted_gross_income: float | None, state_tax: float | None
) -> tuple[str, ...]:
    """Return the CA line-conditional ids the graph test selects, for OTS.

    OTS claims no renter's credit either. The graph reports it when line 17 is
    within the Qualification Record's limit and line 35 is positive; on OTS,
    with no line 34, line 61 or other credit, line 35 is positive exactly when
    state_total_tax is.
    """
    limits = _CA_RENTERS_CREDIT_AGI_LIMITS.get(row.year)
    if not (
        row.state == "CA"
        and row.engine == "ots"
        and limits is not None
        and state_adjusted_gross_income is not None
        and state_tax
    ):
        return ()
    low, high = limits
    limit = low if row.status in ("Single", "Married/Sep") else high
    if state_adjusted_gross_income <= limit:
        return (CA_RENTERS_CREDIT_ID,)
    return ()


NJ_PROPERTY_TAX_ID = "nj.nj_1040.line_41.property_tax_deduction_not_claimed"
_NJ_PROPERTY_TAX_YEARS: tuple[int, ...] = (2024, 2025)
_NJ_PROPERTY_TAX_TEXT = (
    "New Jersey NJ-1040 line 41 deducts property taxes paid on a New Jersey "
    "main home, by a homeowner or, as 18% of rent, by a tenant (Worksheet H; "
    "instructions, lines 40a-41). No input carries property taxes or rent, so "
    "without state_facts.NJ(property_tax_deduction=...) the return claims no "
    "deduction, as a filer taking the $50 property tax credit (line 56, a "
    "payment) or not eligible would. An eligible filer for whom the deduction "
    "is the greater benefit owes less New Jersey tax than reported."
)


def nj_property_tax_assumption(
    row: FactRow, supplied: Mapping[str, object]
) -> Assumption | None:
    """Return the NJ line 41 convention on graph returns that omit the fact."""
    if not (
        row.state == "NJ"
        and row.engine == "graph"
        and row.year in _NJ_PROPERTY_TAX_YEARS
        and supplied.get("property_tax_deduction") is None
    ):
        return None
    return Assumption(
        id=NJ_PROPERTY_TAX_ID,
        state="NJ",
        input_path="state_facts.NJ.property_tax_deduction",
        value=0,
        text=_NJ_PROPERTY_TAX_TEXT,
    )


NJ_FEDERAL_WAGES_ID = "nj.nj_1040.line_15.federal_wages"
_NJ_FEDERAL_WAGES_TEXT = (
    "NJ-1040 line 15 wages are taken as w2_income, federal W-2 box 1. The "
    "instructions take line 15 from W-2 box 16, state wages: New Jersey taxes "
    "employee contributions to retirement plans other than 401(k) plans (such "
    "as 403(b) and 457(b) plans), and some Section 125 cafeteria plan "
    "amounts, which box 1 leaves out (NJ-1040 instructions, Line 15). With "
    "such contributions, New Jersey tax is understated. "
)
_NJ_FEDERAL_WAGES_REMEDY: dict[Engine, str] = {
    "graph": "Pass state_facts.NJ(state_wages=...) with W-2 box 16.",
    "ots": (
        "OTS cannot take box 16; backend='graph' takes it as "
        "state_facts.NJ(state_wages=...)."
    ),
}
NJ_FEDERAL_GAINS_ID = "nj.nj_1040.line_19.federal_gains"
_NJ_FEDERAL_GAINS_TEXT = (
    "NJ-1040 line 19 (Schedule NJ-DOP) takes short_term_capital_gains plus "
    "long_term_capital_gains as given. New Jersey allows no carryback or "
    "carryover of losses (NJ-1040 instructions, Reporting Losses; Schedule "
    "NJ-DOP), so a federal net gain or loss that includes a capital loss "
    "carryover understates line 19 and New Jersey tax. Differences between "
    "New Jersey and federal basis are not adjusted either."
)


NJ_OTS_RETIREMENT_EXCLUSION_ID = "nj.nj_1040.line_28b.not_computed"
_NJ_OTS_RETIREMENT_EXCLUSION_TEXT = (
    "OTS does not compute NJ-1040 lines 28a and 28b: it reads both as prepared "
    "amounts, and tenforty passes it none. A filer (or, on a joint return, a "
    "spouse) who was 62 or older on December 31, with line 27 total income of "
    "$150,000 or less and lines 15, 18, 21 and 22 (wages, business, "
    "partnership and S corporation income) of $3,000 or less, excludes up to "
    "$100,000 joint, $75,000 single, head of household or widow(er), $50,000 "
    "separate, less above $100,000 of line 27 (NJ-1040 instructions, Lines 28a "
    "and 28b, Worksheet D). The inputs here meet the income tests, so if anyone "
    "on the return is 62 or older, New Jersey tax is overstated. "
    "backend='graph' computes lines 28a to 28c for 2024 and 2025."
)
_NJ_FILING_THRESHOLD: dict[str, float] = {
    "Single": 10_000.0,
    "Married/Sep": 10_000.0,
    "Married/Joint": 20_000.0,
    "Head_of_House": 20_000.0,
    "Widow(er)": 20_000.0,
}


def _nj_ots_retirement_exclusion_applies(
    row: FactRow, inputs: Mapping[str, object]
) -> bool:
    """Whether an OTS NJ return meets Worksheet D's income tests.

    The lines are the ones the OTS map fills: line 15 wages, 16a interest, 17
    dividends, 18 business, 19 gains and 23 rents, each with a loss entered as
    nothing. Age is not tested: the flags say 65, and 62 is enough.
    """

    def amount(name: str) -> float:
        return float(inputs.get(name) or 0)

    earned = amount("w2_income") + max(amount("self_employment_income"), 0.0)
    total = (
        earned
        + amount("taxable_interest")
        + amount("ordinary_dividends")
        + max(
            amount("short_term_capital_gains") + amount("long_term_capital_gains"),
            0.0,
        )
        + max(amount("rental_income"), 0.0)
    )
    threshold = _NJ_FILING_THRESHOLD.get(row.status, 10_000.0)
    return earned <= 3_000 and threshold < total <= 150_000


def nj_line_assumptions(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the NJ readings of federal wages and gains, and OTS's line 28b.

    Both apply on OTS and the graph alike: both enter w2_income on NJ-1040
    line 15 and the federal gains on line 19. The graph reports the wage
    reading only while state_facts.NJ.state_wages is absent. OTS also reports
    that it leaves out the retirement exclusions where the income tests hold.
    """
    if not (row.state == "NJ" and row.engine):
        return ()
    records = []
    if inputs.get("w2_income") and (
        row.engine == "ots" or supplied.get("state_wages") is None
    ):
        records.append(
            Assumption(
                id=NJ_FEDERAL_WAGES_ID,
                state="NJ",
                input_path="state_facts.NJ.state_wages",
                value="w2_box_1",
                text=_NJ_FEDERAL_WAGES_TEXT + _NJ_FEDERAL_WAGES_REMEDY[row.engine],
            )
        )
    if inputs.get("short_term_capital_gains") or inputs.get("long_term_capital_gains"):
        records.append(
            Assumption(
                id=NJ_FEDERAL_GAINS_ID,
                state="NJ",
                input_path=None,
                value="federal_figures",
                text=_NJ_FEDERAL_GAINS_TEXT,
            )
        )
    if row.engine == "ots" and _nj_ots_retirement_exclusion_applies(row, inputs):
        records.append(
            Assumption(
                id=NJ_OTS_RETIREMENT_EXCLUSION_ID,
                state="NJ",
                input_path=None,
                value="not_computed",
                text=_NJ_OTS_RETIREMENT_EXCLUSION_TEXT,
            )
        )
    return tuple(records)


NY_414H_ID = "ny.it201.line_21.no_414h_contributions"
NY_414H_FACT = "public_employee_414h_contributions"
_NY_414H_TEXT = (
    "New York Form IT-201 line 21 is 0: no public-employee 414(h) retirement "
    "contributions are added back. A public employee of New York State or its "
    "local governments adds the 414(h) contributions shown on Form W-2, which "
    "federal wages leave out (IT-201-I line 21); each $1,000 of them adds about "
    "$40 to $109 of State tax, by bracket. "
)


def ny_414h_assumption(row: FactRow, inputs: Mapping[str, object]) -> Assumption | None:
    """Return the OTS no-414(h) reading on a NY return with wages.

    OTS has no input for line 21, so every OTS NY return with wages reports it.
    """
    if not (row.state == "NY" and row.engine != "graph" and inputs.get("w2_income")):
        return None
    return Assumption(
        id=NY_414H_ID,
        state="NY",
        input_path=None,
        value=0,
        text=_NY_414H_TEXT
        + "This backend cannot add them; graph 2024-2025 takes them as "
        f"state_facts.NY({NY_414H_FACT}=...).",
    )


RENTAL_QBI_ID = "federal.qbi.rental_not_qualified_ots_pre_2024"
_RENTAL_QBI_YEARS: tuple[int, ...] = tuple(range(2018, 2024))
_RENTAL_QBI_TEXT = (
    "OTS before 2024 computes no QBI deduction (Form 8995 "
    "is not orchestrated, tenforty-nt4h), so the computation excludes "
    "rental_income from the QBI deduction, as if the rental were not a section "
    "199A qualified trade or business. A rental that qualifies under section "
    "199A may change the deduction and the tax (2018 Form 1040 instructions, "
    "QBI worksheet, p. 38). backend='graph' covers 2024-2025 only, and "
    "2024-2025 do not include rental income in QBI either (tenforty-iprv)."
)


def rental_qbi_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the nonqualifying-rental convention where OTS applied it.

    It applies to an OTS return for 2018-2023 with a nonzero rental_income. OTS
    2024 and later do not carry this record, but they do not include rental
    income in QBI either (tenforty-iprv).
    """
    if not (
        row.engine == "ots"
        and row.year in _RENTAL_QBI_YEARS
        and inputs.get("rental_income")
    ):
        return None
    return Assumption(
        id=RENTAL_QBI_ID,
        state=None,
        input_path=None,
        value="not_qualified",
        text=_RENTAL_QBI_TEXT,
    )


OTS_DEPENDENT_CREDITS_ID = "federal.schedule_8812.credits_not_applied_ots_pre_2023"
_OTS_DEPENDENT_CREDITS_YEARS: tuple[int, ...] = tuple(range(2018, 2023))
_OTS_DEPENDENT_CREDITS_TEXT = (
    "OTS before 2023 takes the child tax credit and the credit for other "
    "dependents as a supplied line (Form 1040 line 12a for 2018, 13a for 2019, "
    "19 for 2020-2022) that tenforty does not fill, so neither credit is "
    "applied: num_dependents does not reduce federal_total_tax, and "
    "federal_child_tax_credit is 0. federal_total_tax can be overstated by up "
    "to $2,000 per qualifying child and $500 per other dependent, limited to "
    "the tax. backend='graph' covers 2024-2025 only."
)
_OTS_DEPENDENT_CREDITS_2021_TEXT = (
    "OTS for 2021 takes the credits as a supplied line that tenforty does not "
    "fill, so the credit for other dependents (Schedule 8812 line 14h, Form "
    "1040 line 19) is not applied: federal_total_tax can be overstated by up "
    "to $500 per eligible other dependent, limited to "
    "the tax, and federal_child_tax_credit is 0. The 2021 child tax credit is "
    "refundable for a filer whose main home was in the United States for more "
    "than half of 2021, or a bona fide resident of Puerto Rico (Schedule 8812 "
    "line 14i, Form 1040 line 28): a payment outside federal_total_tax, not "
    "reported. For other filers (Schedule 8812 Part I-C) the part of it that "
    "reduces the tax is not applied either. Advance child tax credit payments "
    "(Letter 6419) are not reconciled, so a repayment of excess advance "
    "payments (Schedule 2 line 19) is not included. backend='graph' covers "
    "2024-2025 only."
)


def ots_dependent_credits_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the unapplied dependent credits on an OTS 2018-2022 return with dependents."""
    num_dependents = inputs.get("num_dependents")
    if not (
        row.engine == "ots"
        and row.year in _OTS_DEPENDENT_CREDITS_YEARS
        and isinstance(num_dependents, int)
        and not isinstance(num_dependents, bool)
        and num_dependents > 0
    ):
        return None
    return Assumption(
        id=OTS_DEPENDENT_CREDITS_ID,
        state=None,
        input_path=None,
        value="not_applied",
        text=(
            _OTS_DEPENDENT_CREDITS_2021_TEXT
            if row.year == 2021
            else _OTS_DEPENDENT_CREDITS_TEXT
        ),
    )


OTS_ITEMIZED_ELECTION_ID = (
    "federal.schedule_a.line_18.election_not_applied_ots_pre_2020"
)
_OTS_ITEMIZED_ELECTION_YEARS: tuple[int, ...] = (2018, 2019)
_OTS_ITEMIZED_ELECTION_TEXT = (
    "OTS for 2018 and 2019 has no Schedule A line 18 election to itemize and "
    "always takes the larger of the standard deduction and Schedule A, so "
    "standard_or_itemized='Itemized' was not applied: OTS did not report "
    "taking Schedule A on this return. If you must itemize, as a "
    "married-filing-separately filer whose spouse itemizes must (IRC "
    "63(c)(6)(A)), federal_total_tax can be understated. backend='graph' "
    "covers 2024-2025 only."
)


def ots_itemized_election_assumption(
    row: FactRow, inputs: Mapping[str, object], itemizes: bool | None
) -> Assumption | None:
    """Return the unapplied 'Itemized' election where OTS 2018-2019 did not itemize.

    ``itemizes`` is the program's own report of its deduction choice; a return
    that itemized anyway applied the election in effect and carries no record.
    """
    if not (
        row.engine == "ots"
        and row.year in _OTS_ITEMIZED_ELECTION_YEARS
        and inputs.get("standard_or_itemized") == "Itemized"
        and itemizes is not True
    ):
        return None
    return Assumption(
        id=OTS_ITEMIZED_ELECTION_ID,
        state=None,
        input_path=None,
        value="larger_deduction",
        text=_OTS_ITEMIZED_ELECTION_TEXT,
    )


_OTS_NO_NIIT_OR_MEDICARE_YEARS: tuple[int, ...] = tuple(range(2018, 2024))

OTS_NIIT_ID = "federal.form_8960.niit_not_computed_ots_pre_2024"
NIIT_THRESHOLDS: dict[str, int] = {
    "Single": 200_000,
    "Head_of_House": 200_000,
    "Married/Joint": 250_000,
    "Widow(er)": 250_000,
    "Married/Sep": 125_000,
}
"""IRC 1411(b) thresholds by filing status, not indexed for inflation."""
NIIT_INVESTMENT_INPUTS: tuple[str, ...] = (
    "taxable_interest",
    "ordinary_dividends",
    "short_term_capital_gains",
    "long_term_capital_gains",
    "rental_income",
    "schedule_1_income",
)
"""Inputs that can carry net investment income (Form 8960 lines 1-7).

Dividends count once, as the larger of ``ordinary_dividends`` and
``qualified_dividends``: qualified dividends are part of ordinary dividends.
``schedule_1_income`` can hold substitute interest and dividend payments
(Form 8960 instructions, line 7).
"""
NIIT_INCOME_INPUTS: tuple[str, ...] = (
    "w2_income",
    *NIIT_INVESTMENT_INPUTS,
    "self_employment_income",
)
"""Inputs whose positive amounts sum to an upper bound on modified AGI."""

OTS_ADDITIONAL_MEDICARE_ID = (
    "federal.form_8959.additional_medicare_not_computed_ots_pre_2024"
)
ADDITIONAL_MEDICARE_THRESHOLDS: dict[str, int] = {
    "Single": 200_000,
    "Head_of_House": 200_000,
    "Widow(er)": 200_000,
    "Married/Joint": 250_000,
    "Married/Sep": 125_000,
}
"""IRC 3101(b)(2) thresholds by filing status, not indexed for inflation."""

_FILING_STATUS_NAMES = {
    "Single": "Single",
    "Head_of_House": "Head of Household",
    "Married/Joint": "Married/Joint",
    "Widow(er)": "Widow(er)",
    "Married/Sep": "Married/Sep",
}


def _finite_amount(inputs: Mapping[str, object], name: str) -> float:
    amount = inputs.get(name)
    if not isinstance(amount, (int, float)) or isinstance(amount, bool):
        return 0.0
    return float(amount) if math.isfinite(amount) else 0.0


def _positive_amount(inputs: Mapping[str, object], name: str) -> float:
    amount = inputs.get(name)
    if not isinstance(amount, (int, float)) or isinstance(amount, bool):
        return 0.0
    return max(0.0, float(amount))


def _positive_income(inputs: Mapping[str, object], name: str) -> float:
    if name == "ordinary_dividends":
        return max(
            _positive_amount(inputs, "ordinary_dividends"),
            _positive_amount(inputs, "qualified_dividends"),
        )
    return _positive_amount(inputs, name)


def ots_niit_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the uncomputed NIIT on an OTS 2018-2023 return where it could apply.

    The trigger reads only inputs: some positive investment input, and the sum
    of the positive income inputs (an upper bound on modified AGI) over the
    filing status's threshold. The tax can still be zero on such a return.
    """
    threshold = NIIT_THRESHOLDS.get(row.status)
    if not (
        row.engine == "ots"
        and row.year in _OTS_NO_NIIT_OR_MEDICARE_YEARS
        and threshold is not None
        and any(_positive_income(inputs, name) for name in NIIT_INVESTMENT_INPUTS)
        and sum(_positive_income(inputs, name) for name in NIIT_INCOME_INPUTS)
        > threshold
    ):
        return None
    return Assumption(
        id=OTS_NIIT_ID,
        state=None,
        input_path=None,
        value="not_computed",
        text=(
            "OTS before 2024 does not compute the net investment income tax "
            "(Form 8960 is not orchestrated), so federal_niit is 0 and "
            "federal_total_tax leaves it out. The tax is 3.8% of the smaller of "
            "net investment income and modified AGI over "
            f"${threshold:,} for {_FILING_STATUS_NAMES[row.status]} (Form 8960 "
            "instructions). This return has a positive input that can be "
            "investment income, and the positive amounts of its income inputs "
            "add up to more than that, so the tax may apply; it is zero if "
            "none of that input is investment income, and can be zero once "
            "losses, adjustments and deductions are counted. "
            "backend='graph' covers 2024-2025 only."
        ),
    )


def ots_additional_medicare_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the uncomputed Additional Medicare Tax on an OTS 2018-2023 return.

    The trigger is w2_income (W-2 box 1) over the filing status's threshold.
    Box 5 Medicare wages can exceed box 1, so the tax can also apply below it.
    """
    threshold = ADDITIONAL_MEDICARE_THRESHOLDS.get(row.status)
    if not (
        row.engine == "ots"
        and row.year in _OTS_NO_NIIT_OR_MEDICARE_YEARS
        and threshold is not None
        and _positive_amount(inputs, "w2_income") > threshold
    ):
        return None
    return Assumption(
        id=OTS_ADDITIONAL_MEDICARE_ID,
        state=None,
        input_path=None,
        value="not_computed",
        text=(
            "OTS before 2024 does not compute Additional Medicare Tax (Form 8959 "
            "is not orchestrated), so federal_additional_medicare_tax is 0 and "
            "federal_total_tax leaves it out. The tax is 0.9% of Medicare wages "
            f"(W-2 box 5) over ${threshold:,} for "
            f"{_FILING_STATUS_NAMES[row.status]} (Form 8959 instructions), and "
            "w2_income is over that. backend='graph' covers 2024-2025 only."
        ),
    )


AZ_GAIN_ID = "az.long_term_gain.acquired_before_2012"
_AZ_GAIN_FIELD = "post_2011_long_term_capital_gains"
_AZ_GAIN_TEXT = (
    'Arizona Form 140 line 23 instructions: "If the date of acquisition cannot '
    "be determined, the asset is considered to have been acquired before "
    'January 1, 2012." The long-term gains are so treated, with no line 24 '
    "subtraction. 25% of gains on assets verifiably acquired after December 31, "
    "2011 can be subtracted if "
    f"state_facts.AZ({_AZ_GAIN_FIELD}=...) is supplied."
)


def az_long_term_gain_assumption(
    row: FactRow, supplied: Mapping[str, object], inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the line 23 assumption where a gain has no acquisition-date amount."""
    if not (
        row.state == "AZ"
        and row.engine == "graph"
        and supplied.get(_AZ_GAIN_FIELD) is None
        and (inputs.get("long_term_capital_gains") or 0) > 0
    ):
        return None
    return Assumption(
        id=AZ_GAIN_ID,
        state="AZ",
        input_path=f"state_facts.AZ.{_AZ_GAIN_FIELD}",
        value=0,
        text=_AZ_GAIN_TEXT,
    )


MA_COLLECTIBLES_ID = "ma.schedule_b.line_11.collectibles_not_separated"
_MA_COLLECTIBLES_TEXT = (
    "The Massachusetts Form 1 instructions put long-term gain on collectibles "
    "on Schedule B line 11, with its own deduction (line 27) and rate, not "
    "with other long-term gain on Schedule D. collectibles_gain is left in the "
    "Schedule D long-term gain here and taxed at 5%, so the Schedule B "
    "treatment of collectibles is not computed and Massachusetts tax can "
    "differ. There is no Massachusetts input for it yet."
)
MT_SPECIAL_RATE_GAIN_ID = "mt.form_2.line_2.net_long_term_gain_not_entered"
_MT_SPECIAL_RATE_GAIN_TEXT = (
    "Montana Form 2 taxes net long-term capital gain (generally the lesser of "
    "federal Schedule D lines 15 and 16) at its capital gain rates, but no "
    "input reaches Form 2 line 2 here: it stays zero, and all long-term gain, "
    "collectibles_gain and unrecaptured_section_1250_gain included, is taxed "
    "at Montana's ordinary rates, so Montana tax can be too high."
)


def state_special_rate_gain_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the record for a state whose own gain rates ignore the federal split.

    The federal Schedule D Tax Worksheet taxes these gains at up to 25% and
    28%; a state that taxes long-term gain at its own rates does not follow
    that split here. States that tax gains as ordinary income, or start from
    federal tax, need no record.
    """
    collectibles = _positive_income(inputs, "collectibles_gain")
    unrecaptured = _positive_income(inputs, "unrecaptured_section_1250_gain")
    if row.engine != "graph":
        return None
    if row.state == "MA" and collectibles > 0:
        return Assumption(
            id=MA_COLLECTIBLES_ID,
            state="MA",
            input_path="collectibles_gain",
            value=collectibles,
            text=_MA_COLLECTIBLES_TEXT,
        )
    if row.state == "MT" and collectibles + unrecaptured > 0:
        return Assumption(
            id=MT_SPECIAL_RATE_GAIN_ID,
            state="MT",
            input_path=None,
            value=None,
            text=_MT_SPECIAL_RATE_GAIN_TEXT,
        )
    return None


AZ_US_INTEREST_ID = "az.form_140.line_28.us_obligation_interest_taxed"
_AZ_US_INTEREST_YEARS: tuple[int, ...] = (2024, 2025)
_AZ_US_INTEREST_TEXT = (
    "Arizona Form 140 line 28 subtracts interest on U.S. Government "
    "obligations, such as savings bonds and Treasury bills, included in "
    "federal income. No input separates it from taxable_interest, or from "
    "fund dividends paid from it in ordinary_dividends, so none was "
    "subtracted: Arizona tax is too high by 2.5% of any such interest "
    "(tenforty-s48h.91). There is no input for it yet."
)


def az_us_obligation_interest_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the line 28 reading on a 2024-2025 AZ return with interest or dividends.

    Both engines tax U.S. obligation interest inside taxable_interest and
    ordinary_dividends, so both report it.
    """
    if not (
        row.state == "AZ"
        and row.engine in ("ots", "graph")
        and row.year in _AZ_US_INTEREST_YEARS
        and (inputs.get("taxable_interest") or inputs.get("ordinary_dividends"))
    ):
        return None
    return Assumption(
        id=AZ_US_INTEREST_ID,
        state="AZ",
        input_path=None,
        value="taxed",
        text=_AZ_US_INTEREST_TEXT,
    )


OTS_SEPARATE_SPOUSE_IDS: dict[str, str] = {
    "CA": "ca.ots.form_540.line_18.separate_spouse_not_known",
    "AZ": "az.ots.form_140.line_43.separate_spouse_not_known",
    "NY": "ny.ots.it201.line_34.separate_spouse_not_known",
}
_OTS_SEPARATE_SPOUSE_TEXT: dict[str, str] = {
    "CA": (
        "OTS takes the larger of California itemized deductions and the "
        "standard deduction on Form 540 line 18, with no input for the "
        "spouse's choice. The booklet (line 18) requires married/RDP filing "
        "separately spouses to 'either both itemize your deductions (even if "
        "the itemized deductions of one spouse/RDP are less than the standard "
        "deduction) or both take the standard deduction.' If the spouse made "
        "the other choice, line 18 is wrong: overstated by up to the standard "
        "deduction when the spouse itemizes, understated by the itemized "
        "excess when the spouse takes the standard deduction. See "
        "docs/states/CA.md. The graph backend computes it from "
        "state_facts.CA(spouse_claims_itemized_deductions=...)."
    ),
    "AZ": (
        "OTS takes the Arizona standard deduction on Form 140 line 43 on "
        "every return tenforty sends it, with no input for the spouse's "
        "choice. The instructions (page 5, Box 6) require spouses filing "
        "separately to both itemize or both take the standard deduction: 'If "
        "one of you itemizes, you both must itemize.' If the spouse itemizes, "
        "this return must itemize too, even below the standard deduction, so "
        "line 43 is overstated by up to the standard deduction. See "
        "docs/states/AZ.md. The graph backend computes it from "
        "state_facts.AZ(spouse_claims_itemized_deductions=...)."
    ),
    "NY": (
        "OTS takes the larger of the New York itemized deduction (IT-196) and "
        "the standard deduction on IT-201 line 34, with no input for the "
        "spouse's choice. The instructions (line 34) say separate filers "
        "'both ... must take the standard deduction unless both of you choose "
        "to itemize deductions on your New York returns.' If the spouse made "
        "the other choice, line 34 is wrong: overstated by up to the $8,000 "
        "standard deduction when the spouse itemizes, understated by the "
        "itemized excess when the spouse takes the standard deduction. See "
        "docs/states/NY.md. The graph backend computes it from "
        "state_facts.NY(spouse_claims_itemized_deductions=...)."
    ),
}


def ots_separate_spouse_assumption(row: FactRow) -> Assumption | None:
    """Return the OTS spouse-consistency reading on a CA, AZ or NY separate return.

    Each form makes separate filers both itemize or both take the standard
    deduction. OTS has no input for the spouse's choice: it takes the larger
    (CA_540 and NY_IT201, every release) or, as tenforty maps it, always the
    standard deduction (AZ_140 L43_Deductions: Standard). Reported on every
    OTS Married/Sep return in those states, the case the rule can change.
    """
    if not (
        row.engine == "ots"
        and row.status == "Married/Sep"
        and row.state in OTS_SEPARATE_SPOUSE_IDS
    ):
        return None
    return Assumption(
        id=OTS_SEPARATE_SPOUSE_IDS[row.state],
        state=row.state,
        input_path=None,
        value="standard_deduction" if row.state == "AZ" else "larger_of",
        text=_OTS_SEPARATE_SPOUSE_TEXT[row.state],
    )


MI_US_INTEREST_ID = "mi.schedule_1.line_10.us_obligation_interest_taxed"
MI_NET_OF_ENTERED_ID = "mi.schedule_1.line_31.net_of_entered_amounts"
_MI_YEARS: tuple[int, ...] = (2024, 2025)


def mi_line_assumptions(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the MI reading of Schedule 1 line 31.

    Graph only (OTS refuses every Michigan return). A nonzero supplied
    subtractions is read net of the exempt part of schedule_1_income tenforty
    subtracts itself, which is reported where that part is nonzero.
    """
    if not (row.state == "MI" and row.engine == "graph" and row.year in _MI_YEARS):
        return ()
    records = []
    other_income = max(_whole_dollars(inputs.get("schedule_1_income")), 0)
    exempt_other = max(
        other_income - _whole_dollars(supplied.get("taxable_other_income")), 0
    )
    if supplied.get("subtractions") and exempt_other:
        records.append(
            Assumption(
                id=MI_NET_OF_ENTERED_ID,
                state="MI",
                input_path=None,
                value="net_of_entered_amounts",
                text=(
                    f"Michigan Schedule 1 line 31: tenforty subtracted "
                    f"${exempt_other:,} itself (the part of schedule_1_income "
                    "that is not taxable_other_income), and "
                    "state_facts.MI.subtractions was read as the rest of line "
                    "31. If the supplied total already includes it, that amount "
                    "is subtracted twice: take it out of the fact."
                ),
            )
        )
    return tuple(records)


IL_NET_OF_ENTERED_ID = "il.schedule_m.line_42.net_of_entered_amounts"
_IL_YEARS: tuple[int, ...] = (2024, 2025)


def il_line_assumptions(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the IL reading of a supplied other_subtractions (line 7).

    Graph only (OTS has no Illinois return). tenforty subtracts the part of
    tax_exempt_interest that is not taxable_exempt_interest and the part of a
    positive schedule_1_income that is not taxable_other_income itself, so a
    nonzero other_subtractions is read as the rest of the subtractions, and
    that reading is reported with the amount tenforty entered.
    """
    if not (row.state == "IL" and row.engine == "graph" and row.year in _IL_YEARS):
        return ()
    if not supplied.get("other_subtractions"):
        return ()
    exempt_interest = max(
        _whole_dollars(inputs.get("tax_exempt_interest"))
        - _whole_dollars(supplied.get("taxable_exempt_interest")),
        0,
    )
    other_income = max(_whole_dollars(inputs.get("schedule_1_income")), 0)
    exempt_other = max(
        other_income - _whole_dollars(supplied.get("taxable_other_income")), 0
    )
    entered = exempt_interest + exempt_other
    if not entered:
        return ()
    return (
        Assumption(
            id=IL_NET_OF_ENTERED_ID,
            state="IL",
            input_path=None,
            value="net_of_entered_amounts",
            text=(
                f"Illinois subtractions: tenforty subtracted ${entered:,} itself "
                "(the part of tax_exempt_interest that is not "
                "taxable_exempt_interest, and the part of schedule_1_income "
                "that is not taxable_other_income, on IL-1040 lines 5 to 7), "
                "and state_facts.IL.other_subtractions was read as the rest. If "
                "the supplied amount already includes it, that amount is "
                "subtracted twice: take it out of the fact."
            ),
        ),
    )


ME_DEPENDENT_CREDIT_ID = "me.schedule_a.line_1.dependent_credit_refundable"
_ME_DEPENDENT_CREDIT_TEXT = {
    2024: (
        "The Maine dependent exemption tax credit (Schedule A line 1) is $300 "
        "for each qualifying child or dependent for whom the federal child tax "
        "credit or credit for other dependents can be claimed (Form 1040ME line "
        "13a), less $7.50 for each $1,000 or part of Maine AGI over $200,000 "
        "($400,000 married filing jointly). It is refundable for Maine "
        "residents, so it is paid like a payment: state_total_tax (Form 1040ME "
        "line 24, net tax) does not subtract it, and it is not computed."
    ),
    2025: (
        "The Maine dependent exemption tax credit (Schedule A line 1) is $305 "
        "for each qualifying child or dependent (Form 1040ME line 13a) age 6 or "
        "older and $610 for each under 6 at the end of 2025, less $20 for each "
        "$500 or part of Maine AGI over $100,000 single, $125,000 head of "
        "household, $150,000 married filing jointly or qualifying surviving "
        "spouse, or $75,000 married filing separately. It is refundable for "
        "Maine residents, so it is paid like a payment: state_total_tax (Form "
        "1040ME line 24, net tax) does not subtract it, and it is not computed."
    ),
}


ME_EARNED_INCOME_CREDIT_ID = "me.schedule_a.line_4.earned_income_credit_refundable"
_ME_EARNED_INCOME_CREDIT_TEXT = (
    "The Maine earned income tax credit (Schedule A line 4) is 25% of the "
    "federal earned income credit, or 50% for a filer with no qualifying "
    "child. It is refundable for Maine residents, so it is paid like a "
    "payment: state_total_tax (Form 1040ME line 24, net tax) does not "
    "subtract it, and it is not computed."
)


# State, return line(s) for 2024 and 2025, and any eligibility caveat.
_STATE_EIC_LINES = {
    "CA": (
        "California Form 540",
        75,
        75,
        "California can allow an ITIN and uses its own earned income rules.",
    ),
    "IL": (
        "Illinois IL-1040",
        29,
        29,
        (
            "Illinois allows filers without a qualifying child from age 18, including "
            "ages 18 to 24 and 65 or older. A filer, spouse or child can use an "
            "Individual Taxpayer Identification Number (ITIN). Other federal tests still apply. "
            "Check Schedule IL-E/EITC even if the federal credit is zero."
        ),
    ),
    "MA": (
        "Massachusetts Form 1",
        43,
        43,
        "Massachusetts eligibility can differ from federal eligibility.",
    ),
    "MI": ("Michigan MI-1040", 27, 28, ""),
    "NJ": (
        "New Jersey NJ-1040",
        58,
        58,
        "New Jersey can allow a credit even when the federal age test fails.",
    ),
    "NY": (
        "New York IT-201",
        65,
        65,
        "The household credit can reduce the New York credit. A noncustodial parent may qualify separately on line 66.",
    ),
    "OR": (
        "Oregon OR-40",
        36,
        37,
        "Oregon can allow a credit for filers using an ITIN.",
    ),
    "IA": ("Iowa IA 1040", 25, 25, ""),
}


def screen_state_eic(row: FactRow, federal_eic: float | None) -> bool:
    """Maine eligibility and Iowa's 2025 manifest already cover determined claims."""
    if row.engine != "graph" or row.year not in (2024, 2025):
        return False
    if row.state == "ME" or (row.state == "IA" and row.year == 2025):
        return federal_eic is None
    return row.state in _STATE_EIC_LINES


def state_eic_notice(
    row: FactRow, *, undetermined: bool, has_dependents: bool
) -> Assumption:
    if row.state == "ME":
        ident = ME_EARNED_INCOME_CREDIT_ID
        text = _ME_EARNED_INCOME_CREDIT_TEXT
    else:
        assert row.state is not None
        form, first, second, caveat = _STATE_EIC_LINES[row.state]
        line = first if row.year == 2024 else second
        ident = f"{row.state.lower()}.earned_income_credit.not_included"
        text = f"state_total_tax excludes the refundable earned income credit on {form} line {line}."
        if caveat:
            text += " " + caveat
        if row.state == "IL":
            if row.status == "Married/Sep":
                text += " A separate filer must have a qualifying child and satisfy the federal separated-spouse test."
            if has_dependents:
                text += (
                    " If you qualify for the Illinois credit with a dependent child under 12, "
                    "also check the refundable Illinois Child Tax Credit in Step 5, excluded from state_total_tax."
                )
        if row.state == "NJ" and row.status == "Married/Sep":
            text += (
                " A separate filer must have a qualifying child who lived with "
                "them for more than half the year and must have lived apart from "
                "their spouse for the last six months. A separation document "
                "and separate households at year end alone do not qualify."
            )
    if undetermined:
        text += (
            " The federal credit is undetermined. Supply eitc_eligible and, if eligible, "
            "num_eitc_children"
        )
        if row.state == "NJ" and row.status == "Married/Sep":
            text += " and any missing separation facts"
        text += " to determine the federal amount."
    return Assumption(
        id=ident,
        state=row.state,
        input_path="eitc_eligible",
        value="undetermined" if undetermined else "not_subtracted",
        text=text,
    )


ME_SEPARATE_SPOUSE_EXEMPTION_ID = "me.form_1040me.line_13.spouse_exemption_not_included"
ME_TWO_EXEMPTIONS: dict[int, int] = {2024: 10_000, 2025: 10_300}
"""Form 1040ME line 18 for two line 13 exemptions ($5,000 or $5,150 each)."""


_ME_SPOUSE_BOX_SOURCE = {
    2024: "line 17 is federal Form 1040 line 12, whose chart counts the box "
    "only if the spouse had no income, is not filing and cannot be claimed as "
    "a dependent",
    2025: "the Maine Standard Deduction Chart note",
}


def _me_separate_spouse_exemption_text(year: int, supplied: int | None) -> str:
    total = ME_TWO_EXEMPTIONS[year]
    if supplied is None:
        line_13 = (
            "line 13 counts one exemption by default, so Maine taxable income "
            f"can be too high by up to ${total // 2:,}"
        )
    else:
        line_13 = (
            f"the dependent_exemptions total supplied (${supplied:,} after "
            "rounding to whole dollars) is used as given and is less than the "
            f"two-exemption total of ${total:,}, so Maine taxable income can be "
            f"too high by up to ${total - supplied:,}"
        )
    return (
        "On a married-filing-separately return, a spouse box (spouse_65_or_older "
        "or spouse_blind) counts on Form 1040ME line 17 only if you can claim an "
        f"exemption for your spouse ({_ME_SPOUSE_BOX_SOURCE[year]}), and that "
        "same exemption makes line 13 two exemptions. The spouse's box enters "
        f"the line 17 standard deduction calculation, but {line_13}. Pass "
        f"dependent_exemptions={total} (the line 18 total for two exemptions) to "
        "include the spouse's exemption."
    )


def me_separate_spouse_exemption_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Record a Maine separate return that takes a spouse box without the spouse's exemption.

    Graph only (OTS has no Maine program). The chart counts boxes 12c and 12d
    on a separate return only when the spouse's exemption can be claimed,
    which also gives line 13 two exemptions. The forms round
    dependent_exemptions to whole dollars and take the greater of it and one
    exemption (MEME1040_2024.hs and MEME1040_2025.hs, lines 134-140), so the
    record is suppressed once the rounded total reaches two exemptions. A
    total at or below one exemption leaves the one-exemption default
    (one_exemption); one between is used as given (below_two_exemptions).
    """
    if not (
        row.state == "ME"
        and row.engine == "graph"
        and row.year in ME_TWO_EXEMPTIONS
        and row.status == OTSFilingStatus.MARRIED_SEPARATE.value
        and (inputs.get("spouse_65_or_older") or inputs.get("spouse_blind"))
    ):
        return None
    total = ME_TWO_EXEMPTIONS[row.year]
    supplied = _whole_dollars(inputs.get("dependent_exemptions"))
    if supplied >= total:
        return None
    above_default = supplied > total // 2
    return Assumption(
        id=ME_SEPARATE_SPOUSE_EXEMPTION_ID,
        state="ME",
        input_path="dependent_exemptions",
        value="below_two_exemptions" if above_default else "one_exemption",
        text=_me_separate_spouse_exemption_text(
            row.year, supplied if above_default else None
        ),
    )


def me_line_assumptions(
    row: FactRow, inputs: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the ME readings of dependents and the earned income credit.

    Graph only (OTS has no Maine program). Maine has no dependent exemption;
    dependents earn the refundable dependent exemption tax credit, and
    eitc_eligible=True the refundable Maine earned income tax credit. Neither
    is in state_total_tax (net tax, before refundable credits), and neither is
    computed. The Maine form does not read the federal credit, so the record
    follows the eligibility input rather than the credit's amount.
    """
    if not (
        row.state == "ME"
        and row.engine == "graph"
        and row.year in _ME_DEPENDENT_CREDIT_TEXT
    ):
        return ()
    records = []
    separate_spouse = me_separate_spouse_exemption_assumption(row, inputs)
    if separate_spouse is not None:
        records.append(separate_spouse)
    if inputs.get("num_dependents"):
        records.append(
            Assumption(
                id=ME_DEPENDENT_CREDIT_ID,
                state="ME",
                input_path="num_dependents",
                value="not_subtracted",
                text=_ME_DEPENDENT_CREDIT_TEXT[row.year],
            )
        )
    if inputs.get("eitc_eligible") is True:
        records.append(
            Assumption(
                id=ME_EARNED_INCOME_CREDIT_ID,
                state="ME",
                input_path="eitc_eligible",
                value="not_subtracted",
                text=_ME_EARNED_INCOME_CREDIT_TEXT,
            )
        )
    return tuple(records)


NC_US_INTEREST_ID = "nc.schedule_s.line_18.us_obligation_interest_taxed"
NC_OTS_OTHER_INCOME_ID = "nc.schedule_s.part_b.ots_other_income_taxed"
NC_OTS_SEPARATE_STANDARD_ID = "nc.d400.line_11.ots_separate_standard_deduction"
_NC_OTS_SEPARATE_STANDARD_TEXT = (
    "OTS gives every North Carolina married-filing-separately return the N.C. "
    "standard deduction (the larger of it and line 11 itemized deductions). The "
    "D-401 Standard Deduction Chart makes it 0 'If spouse claims itemized "
    "deductions', and 0 for anyone not eligible for the federal standard "
    "deduction, which a separate filer is when the spouse itemizes on the "
    "federal return. If the spouse itemizes on either return, this result "
    "understates N.C. taxable income by up to the standard deduction ($12,750 "
    "for 2024 and 2025). The graph backend computes both cases from "
    "state_facts.NC(spouse_claims_itemized_deductions=...) for 2024 and 2025."
)
_NC_YEARS: tuple[int, ...] = (2023, 2024, 2025)
_NC_US_INTEREST_TEXT = (
    "North Carolina D-400 Schedule S line 18 deducts interest on U.S. "
    "obligations, such as savings bonds and Treasury bills and notes, included "
    "in federal income. No input separates it from taxable_interest, or from "
    "fund dividends paid from it in ordinary_dividends, so none was deducted: "
    "North Carolina tax is too high by the flat rate (4.75% for 2023, 4.5% for "
    "2024, 4.25% for 2025) times any such interest (tenforty-s48h.91). There "
    "is no input for it yet."
)
_NC_OTS_OTHER_INCOME_TEXT = (
    "OTS taxes all of schedule_1_income on the North Carolina return. D-400 "
    "Schedule S deducts state and local income tax refunds (line 17) and "
    "taxable Social Security and railroad retirement benefits (line 19), and "
    "the OTS NC_D400 map takes no deduction, so North Carolina tax is too high "
    "by the flat rate times any such amount. backend='graph' (2024 and 2025) "
    "deducts the part outside state_facts.NC(taxable_other_income=...)."
)


def nc_line_assumptions(
    row: FactRow, inputs: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the NC readings of U.S. obligation interest and OTS other income.

    Every OTS married-filing-separately return also reports that OTS took the
    standard deduction without knowing whether the spouse itemizes, the case
    the D-401 chart sets to 0 (tenforty-nbkr).

    Both engines tax U.S. obligation interest inside taxable_interest and
    ordinary_dividends, so both report it. OTS also takes no Schedule S
    deduction for the untaxed part of schedule_1_income, which the graph
    computes from its required fact.
    """
    if row.state != "NC":
        return ()
    records = []
    if row.engine == "ots" and row.status == "Married/Sep":
        records.append(
            Assumption(
                id=NC_OTS_SEPARATE_STANDARD_ID,
                state="NC",
                input_path=None,
                value="standard_deduction",
                text=_NC_OTS_SEPARATE_STANDARD_TEXT,
            )
        )
    if not (row.engine in ("ots", "graph") and row.year in _NC_YEARS):
        return tuple(records)
    if inputs.get("taxable_interest") or inputs.get("ordinary_dividends"):
        records.append(
            Assumption(
                id=NC_US_INTEREST_ID,
                state="NC",
                input_path=None,
                value="taxed",
                text=_NC_US_INTEREST_TEXT,
            )
        )
    if row.engine == "ots" and inputs.get("schedule_1_income"):
        records.append(
            Assumption(
                id=NC_OTS_OTHER_INCOME_ID,
                state="NC",
                input_path="schedule_1_income",
                value="taxed",
                text=_NC_OTS_OTHER_INCOME_TEXT,
            )
        )
    return tuple(records)


def oh_business_income_assumption(
    row: FactRow, supplied: Mapping[str, object], inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the Schedule 1 convention where graph applied it to Ohio.

    The part of schedule_1_income in Ohio AGI (taxable_other_income) may hold
    K-1 or other business income the inputs cannot separate; without the fact
    none of it is treated as Ohio business income. When none of it is in Ohio
    AGI there is no business income deduction to miss.
    """
    taxable_other = supplied.get("taxable_other_income")
    if not (
        row.engine == "graph"
        and row.state == "OH"
        and inputs.get("schedule_1_income")
        and supplied.get("other_business_income") is None
        and not (isinstance(taxable_other, int | float) and taxable_other <= 0)
    ):
        return None
    return Assumption(
        id="oh.it_1040.other_business_income",
        state="OH",
        input_path="state_facts.OH.other_business_income",
        value=0,
        text=(
            "None of schedule_1_income was treated as Ohio business income, so "
            "none of it took the business income deduction. Pass "
            "state_facts.OH(other_business_income=...) with the part that is."
        ),
    )


OH_US_INTEREST_ID = "oh.schedule_of_adjustments.us_obligation_interest_taxed"
_OH_OTS_REMEDY = " backend='graph' computes it for 2024 and 2025."
_OH_OTS_GAPS: tuple[tuple[str, str], ...] = (
    (
        "oh.ots.schedule_1_income.not_deducted",
        (
            "OTS keeps all of schedule_1_income in Ohio AGI. Ohio deducts state and "
            "local income tax refunds, Social Security and certain railroad "
            "benefits (Schedule of Adjustments), so Ohio tax is overstated by up to "
            "the year's top rate (3.125% for 2025) of any such amount."
        ),
    ),
    (
        "oh.ots.business_income_deduction.not_taken",
        (
            "OTS takes no business income deduction: Schedule C and rental profit "
            "are taxed as nonbusiness income. Ohio deducts the first $250,000 "
            "($125,000 married filing separately) of business income and taxes the "
            "rest at 3% (Schedule of Business Income), so Ohio tax can be "
            "overstated."
        ),
    ),
    (
        "oh.ots.joint_filing_credit.not_taken",
        (
            "OTS takes no joint filing credit (Schedule of Credits line 12): 5% to "
            "20% of the tax, up to $650, when each spouse has at least $500 of "
            "qualifying income such as wages. Ohio tax is overstated for such a "
            "couple."
        ),
    ),
    (
        "oh.ots.senior_citizen_credit.not_taken",
        (
            "OTS takes no senior citizen credit (Schedule of Credits line 4): $50 "
            "per return with a filer 65 or older and MAGI less exemptions under "
            "$100,000. Ohio tax is overstated by up to $50."
        ),
    ),
    (
        "oh.ots.earned_income_credit.not_taken",
        (
            "OTS takes no Ohio earned income credit (Schedule of Credits line 13): "
            "30% of the federal earned income credit, nonrefundable. Ohio tax is "
            "overstated by up to that amount."
        ),
    ),
    (
        "oh.ots.exemption.allowed_at_750000",
        (
            "OTS allows the $1,900 personal and dependent exemption at any Ohio "
            "MAGI above $80,000, where the 2025 IT 1040 allows none at MAGI of "
            "$750,000 or more (line 4). If this return's Ohio MAGI is $750,000 or "
            "more, Ohio tax is understated by 3.125% of $1,900, $59.38, per "
            "exemption (upstream OTS defect, docs/upstream-ots-reports.md report "
            "25)."
        ),
    ),
    (
        OH_US_INTEREST_ID,
        (
            "The Schedule of Adjustments deduction for interest and dividends on "
            "U.S. obligations (Treasury bills, notes and bonds, savings bonds, and "
            "fund dividends from them) is taken as 0: no input says how much of "
            "taxable_interest or ordinary_dividends came from them. Ohio does not "
            "tax that income, so if any of it did, Ohio tax is overstated by up to "
            "the year's top rate (3.125% for 2025) of that amount (tenforty-s48h.91)."
        ),
    ),
)


OH_2025_EXEMPTION_MAGI_LIMIT = 750_000
_INCOME_INPUTS = (
    "w2_income",
    "taxable_interest",
    "ordinary_dividends",
    "short_term_capital_gains",
    "long_term_capital_gains",
    "self_employment_income",
    "rental_income",
    "schedule_1_income",
)


def _income_input_total(inputs: Mapping[str, object]) -> float:
    """Bound federal AGI from above by the income inputs' positive parts."""
    total = 0.0
    for name in _INCOME_INPUTS:
        value = inputs.get(name)
        if isinstance(value, int | float) and value > 0:
            total += value
    return total


def oh_ots_assumptions(
    row: FactRow, inputs: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the Ohio rules an OTS return leaves out, where they apply.

    The OTS map passes none of these lines, so OTS computes without them and
    says nothing. Each is reported where the inputs show the return could have
    it; the graph computes or reports each itself.
    """
    if not (row.engine == "ots" and row.state == "OH"):
        return ()
    joint = row.status == "Married/Joint"
    applies = {
        "oh.ots.schedule_1_income.not_deducted": bool(inputs.get("schedule_1_income")),
        "oh.ots.business_income_deduction.not_taken": bool(
            inputs.get("self_employment_income") or inputs.get("rental_income")
        ),
        "oh.ots.joint_filing_credit.not_taken": joint,
        "oh.ots.senior_citizen_credit.not_taken": bool(
            inputs.get("filer_65_or_older")
            or (joint and inputs.get("spouse_65_or_older"))
        ),
        "oh.ots.earned_income_credit.not_taken": inputs.get("eitc_eligible") is True,
        "oh.ots.exemption.allowed_at_750000": row.year == 2025
        and _income_input_total(inputs) >= OH_2025_EXEMPTION_MAGI_LIMIT,
        OH_US_INTEREST_ID: bool(
            inputs.get("taxable_interest") or inputs.get("ordinary_dividends")
        ),
    }
    return tuple(
        Assumption(
            id=ident,
            state="OH",
            input_path=None,
            value=None,
            text=text if ident == OH_US_INTEREST_ID else text + _OH_OTS_REMEDY,
        )
        for ident, text in _OH_OTS_GAPS
        if applies[ident]
    )


OR_SPOUSE_ELIGIBILITY_ID = "or.or_40.line_17c.spouse_eligibility"
OR_US_INTEREST_ID = "or.schedule_or_asc.code_315.us_obligation_interest_taxed"
OR_LOCAL_TAX_ID = "or.local_income_tax_not_included"
OR_ITEMIZED_ID = "or.schedule_or_a.itemized_deductions_not_supplied"
OR_OTS_OTHER_INCOME_ID = "or.ots.schedule_1_income.taxed"
OR_OTS_ITEMIZED_ID = "or.ots.schedule_or_a.itemized_deductions_not_used"
_OR_OTS_REMEDY = " backend='auto' or 'graph' computes it for 2024 and 2025."
_OR_OTS_GAPS: tuple[tuple[str, str], ...] = (
    (
        OR_OTS_OTHER_INCOME_ID,
        (
            "OTS keeps all of schedule_1_income in Oregon income. Oregon "
            "subtracts Social Security (OR-40 line 11), an Oregon income tax "
            "refund (line 12) and railroad retirement benefits (Schedule "
            "OR-ASC), so Oregon tax is overstated by the marginal rate (4.75% "
            "to 9.9%) on any such amount."
        ),
    ),
    (
        OR_OTS_ITEMIZED_ID,
        (
            "OTS takes the Oregon standard deduction (OR-40 line 17), smaller "
            "than the federal itemized amount: the map passes no Schedule OR-A "
            "amount. Oregon takes the larger of its "
            "itemized deductions (federal itemized deductions without Oregon "
            "income tax) and a small standard deduction ($2,745 single for "
            "2024, $2,835 for 2025), so Oregon tax is overstated by the "
            "marginal rate on the difference."
        ),
    ),
    (
        OR_US_INTEREST_ID,
        (
            "Oregon subtracts interest and dividends from U.S. government "
            "bonds and notes included in federal income (Schedule OR-ASC "
            "code 315). No input separates it from taxable_interest or "
            "ordinary_dividends, so none was subtracted: Oregon tax is too high "
            "by the marginal rate (4.75% to 9.9%) on any such income "
            "(tenforty-s48h.91)."
        ),
    ),
)


# OR-40 Table 5 and the line 17 boxes for age 65 (2024 and 2025 instructions).
_OR_STANDARD_DEDUCTION = {
    2024: {
        "Single": 2_745,
        "Married/Joint": 5_495,
        "Married/Sep": 2_745,
        "Head_of_House": 4_420,
        "Widow(er)": 5_495,
    },
    2025: {
        "Single": 2_835,
        "Married/Joint": 5_670,
        "Married/Sep": 2_835,
        "Head_of_House": 4_560,
        "Widow(er)": 5_670,
    },
}


def _or_standard_deduction(row: FactRow, inputs: Mapping[str, object]) -> int:
    """Return OR-40 line 17 for the return: Table 5 plus the age-65 boxes."""
    per_box = 1_200 if row.status in ("Single", "Head_of_House") else 1_000
    spouse_box = row.status in ("Married/Joint", "Married/Sep") and bool(
        inputs.get("spouse_65_or_older")
    )
    boxes = int(bool(inputs.get("filer_65_or_older"))) + int(spouse_box)
    base = _OR_STANDARD_DEDUCTION.get(row.year, _OR_STANDARD_DEDUCTION[2025])
    return base.get(row.status, 0) + per_box * boxes


def or_spouse_eligibility_assumption(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> Assumption | None:
    """Report the OR-40 line 17c conditions when Oregon uses the spouse box."""
    if (
        row.state != "OR"
        or row.year not in (2024, 2025)
        or row.status != "Married/Sep"
        or not inputs.get("spouse_65_or_older")
    ):
        return None
    # OTS takes the standard deduction. The graph follows the spouse's
    # Oregon election if stated, otherwise it compares whole-dollar entries.
    if row.engine == "graph":
        itemizes = supplied.get("spouse_claims_itemized_deductions")
        if itemizes is True or (
            itemizes is None
            and _whole_dollars(supplied.get("itemized_deductions"))
            >= _or_standard_deduction(row, inputs)
        ):
            return None
    return Assumption(
        id=OR_SPOUSE_ELIGIBILITY_ID,
        state="OR",
        input_path="spouse_65_or_older",
        value="estimate",
        text=(
            "Oregon adds $1,000 to the standard deduction for the spouse's age "
            "(Form OR-40, line 17c). This assumes the spouse had no gross income "
            "and is not another taxpayer's dependent (ORS 316.695(7)(a)(B) "
            "and IRC section 151(b))."
        ),
    )


def or_ots_assumptions(
    row: FactRow, inputs: Mapping[str, object]
) -> tuple[Assumption, ...]:
    """Return the Oregon rules an OTS return leaves out, where they apply.

    OTS has an Oregon return only from 2024, which the package computes on the
    graph backend; the tests run OTS Oregon as a reference. Its map passes none
    of these lines. Each is reported where the inputs show the return could
    have it.
    """
    if not (row.engine == "ots" and row.state == "OR"):
        return ()
    federal_itemized = inputs.get("federal_itemized")
    itemized_total = max(
        _whole_dollars(inputs.get("itemized_deductions")),
        _whole_dollars(inputs.get("state_and_local_taxes")),
        _whole_dollars(
            federal_itemized.get("regular_tax")
            if isinstance(federal_itemized, Mapping)
            else None
        ),
    )
    itemizing = itemized_total > _or_standard_deduction(row, inputs)
    applies = {
        OR_OTS_OTHER_INCOME_ID: bool(inputs.get("schedule_1_income")),
        OR_OTS_ITEMIZED_ID: itemizing,
        OR_US_INTEREST_ID: bool(
            inputs.get("taxable_interest") or inputs.get("ordinary_dividends")
        ),
    }
    return tuple(
        Assumption(
            id=ident,
            state="OR",
            input_path=None,
            value=None,
            text=text if ident == OR_US_INTEREST_ID else text + _OR_OTS_REMEDY,
        )
        for ident, text in _OR_OTS_GAPS
        if applies[ident]
    )


TAX_EXEMPT_INTEREST_ID = "state.tax_exempt_interest.not_added"
TAX_EXEMPT_ADDITION_FACTS: dict[str, str] = {
    "AZ": "taxable_exempt_interest",
    "CA": "taxable_exempt_interest",
    "GA": "taxable_exempt_interest",
    "IL": "taxable_exempt_interest",
    "IN": "taxable_exempt_interest",
    "MA": "taxable_exempt_interest",
    "ME": "taxable_exempt_interest",
    "MI": "taxable_exempt_interest",
    "MS": "taxable_exempt_interest",
    "NC": "taxable_exempt_interest",
    "NJ": "taxable_exempt_interest",
    "NY": "taxable_exempt_interest",
    "OH": "taxable_exempt_interest",
    "OR": "taxable_exempt_interest",
    "PA": "taxable_exempt_interest",
    "VA": "taxable_exempt_interest",
}
"""State code to the state fact that supplies its tax-exempt interest addition."""
_TAX_EXEMPT_INTEREST_TEXT = (
    "Tax-exempt interest was not added to state income. Most states with an "
    "income tax tax interest on other states' bonds, and some tax their own, so "
    "state tax may be understated."
)


def state_tax_exempt_interest_assumption(
    row: FactRow, supplied: Mapping[str, object], inputs: Mapping[str, object]
) -> Assumption | None:
    """Return the record for tax-exempt interest a state return left out.

    Either backend: neither adds it to state income. A supplied addition fact,
    an explicit 0 included, settles the amount and suppresses the record.
    """
    if not (
        row.state
        and OTSState(row.state) not in NO_INCOME_TAX_STATES
        and inputs.get("tax_exempt_interest")
    ):
        return None
    fact = TAX_EXEMPT_ADDITION_FACTS.get(row.state)
    if fact is not None and supplied.get(fact) is not None:
        return None
    return Assumption(
        id=TAX_EXEMPT_INTEREST_ID,
        state=row.state,
        input_path="tax_exempt_interest",
        value=0,
        text=_TAX_EXEMPT_INTEREST_TEXT,
    )


RETIREMENT_DISTRIBUTIONS_ID = "federal.retirement_distributions.no_additional_tax"
RETIREMENT_DISTRIBUTIONS_ASSUMPTION = Assumption(
    id=RETIREMENT_DISTRIBUTIONS_ID,
    state=None,
    input_path=None,
    value="qualified",
    text=(
        "taxable_ira_distributions and taxable_pensions are taken as ordinary "
        "income only: tenforty adds no additional tax on them. Additional tax "
        "can be due: the 10% tax on a distribution before age 59 1/2 unless an "
        "exception applies (Form 5329, Schedule 2 line 8), and the excise tax "
        "on a required minimum distribution not taken unless it is waived, "
        "which applies to the amount not distributed rather than to a "
        "distribution. If either applies, the federal tax is understated."
    ),
)


def retirement_distributions_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Report that a taxable IRA or pension distribution owes no additional tax.

    The graph declares this record in its manifest's federal.reported_when.
    """
    if row.engine == "graph" or row.year not in (2024, 2025):
        return None
    if any(
        _positive_amount(inputs, name) > 0
        for name in ("taxable_ira_distributions", "taxable_pensions")
    ):
        return RETIREMENT_DISTRIBUTIONS_ASSUMPTION
    return None


STATE_RETIREMENT_INCOME_ID = "state.retirement_income.not_applied"
_RETIREMENT_INCOME_INPUTS: tuple[str, ...] = (
    "social_security_benefits",
    "taxable_ira_distributions",
    "taxable_pensions",
    "unemployment_compensation",
)
_BENEFIT_SUBTRACTIONS = frozenset(
    {"AZ", "CA", "IL", "IN", "ME", "NC", "OH", "OR", "VA"}
)
_STATE_APPLIES_RETIREMENT_RULE: dict[str, frozenset[str]] = {
    # State subtractions linked to federal Form 1040 line 6b.
    **{
        state: frozenset({"social_security_benefits"})
        for state in _BENEFIT_SUBTRACTIONS | {"NY"}
    },
    # Form 1 builds income from its own lines and has none for Social Security.
    "MA": frozenset({"social_security_benefits"}),
    # Form 80-105 builds income from its own lines and has none for Social
    # Security, which Mississippi exempts; unemployment is refused instead.
    "MS": frozenset({"social_security_benefits"}),
    # NJ-1040 builds income from its own lines and has none for Social
    # Security, which New Jersey exempts; taxable IRA and pension amounts are
    # refused instead.
    "NJ": frozenset(
        {"social_security_benefits", "taxable_ira_distributions", "taxable_pensions"}
    ),
}
_STATE_BUILDS_OWN_INCOME = frozenset({"MS", "NJ", "PA"})
"""Graph state returns that never read federal AGI, so a federal input not
carried to one of their own lines is left out of state income."""
_GROSS_AND_TAXABLE = (
    ("ira_distributions", "taxable_ira_distributions"),
    ("pensions", "taxable_pensions"),
)


def _retirement_relief(state: str, year: int) -> str:
    """State instructions for pension adjustments missing from the federal amounts."""
    return {
        "AZ": "Form 140 lines 29a and 29b allow up to $2,500 per recipient for qualifying federal or Arizona state or local pensions and a separate subtraction for qualifying military retirement pay.",
        "CA": "Schedule CA (540) Part I lines 4 and 5 can require a different taxable basis. Subtract eligible Tier 2 railroad benefits."
        + (
            " Check the exclusion of up to $20,000 for qualifying military retirement or survivor pay."
            if year == 2025
            else ""
        )
        + " Include eligible subtractions in income_subtractions.",
        "IL": "IL-1040 line 5 subtracts qualifying federally taxed pension and IRA distributions. Include the eligible amount once in other_subtractions for this estimate.",
        "IN": "Check Indiana Schedule 2 for the civil service annuity deduction and the military retirement or survivor benefit deduction (Information Bulletin 6).",
        "MA": "Form 1 line 4 excludes qualifying contributory US and Massachusetts public pensions. Check Schedule X line 2 for IRA contributions already taxed by Massachusetts.",
        "MI": "Form 4884 determines the qualifying pension deduction on Schedule 1 line 27. Include the allowed deduction in subtractions.",
        "NC": "Check D-400 Schedule S lines 20 and 21 for Bailey retirement benefits from qualifying vested government plans and qualifying US uniformed services retirement pay.",
        "NY": "IT-201 line 26 fully excludes qualifying New York State, New York local government and federal government pensions. Line 29 excludes up to $20,000 per person of other qualifying pension and annuity income, including qualifying IRA distributions, received at or after age 59½.",
        "OH": f"Check the retirement income credit on Schedule of Credits line 2. Supply retirement_income for it. Qualifying uniformed services retirement income is deductible on Schedule of Adjustments line {33 if year == 2024 else 34}.",
        "OR": "Oregon Publication OR-17 allows a subtraction for the part of a federal pension earned for service before October 1, 1991.",
        "VA": f"Virginia Schedule ADJ code 60 allows a subtraction for qualifying military benefits of up to ${30_000 if year == 2024 else 40_000:,} per eligible recipient.",
    }.get(state, "")


def _state_retirement_text(
    state: str, year: int, engine: str, taxed: list[str], untaxed_gross: list[str]
) -> tuple[str, str]:
    """Return the record's value and text for one state return."""
    parts: list[str] = []
    builds_own = engine == "graph" and state in _STATE_BUILDS_OWN_INCOME
    retirement = bool(
        {"taxable_pensions", "taxable_ira_distributions"}.intersection(taxed)
    )
    relief = _retirement_relief(state, year) if retirement and engine == "graph" else ""
    if taxed and builds_own and state == "MS":
        parts.append(
            f"{', '.join(taxed)} not included in MS income: Form 80-105 builds "
            "income from its own lines and none carries them. Mississippi exempts "
            "qualified retirement income, but an early (nonqualified) "
            "distribution is taxable, so Mississippi tax can be understated if "
            "any of it was early."
        )
    elif builds_own and state == "PA" and retirement:
        parts.append(
            f"{', '.join(taxed)} not included in PA income. Pennsylvania generally exempts eligible retirement benefits. "
            "Early distributions above recovered contributions can be taxable, so the estimate may be too low. Check PA-40 line 1a."
        )
    elif taxed and builds_own:
        parts.append(
            f"{', '.join(taxed)} not included in {state} income: the {state} "
            "return builds income from its own lines, and no input carries this "
            "income to them. Without a state adjustment, "
            "state tax may be understated or overstated."
        )
    elif taxed and engine == "graph" and state == "MA":
        parts.append(
            f"{', '.join(taxed)} reach MA income at their federal taxable "
            "amounts: pensions on Form 1 line 4, IRA distributions on Schedule X "
            "line 2 (Form 1 line 9) and unemployment compensation on line 8a. "
            "Check Massachusetts treatment of taxable amounts and basis."
        )
    elif (relief and state != "CA") or (
        state == "ME" and retirement and engine == "graph"
    ):
        parts.append(
            f"{', '.join(taxed)} reach {state} income at their federal taxable amounts."
        )
    elif taxed and engine == "graph" and state in _BENEFIT_SUBTRACTIONS:
        parts.append(
            f"{', '.join(taxed)} reach {state} income at their federal taxable "
            f"amounts, through federal adjusted gross income. {state}'s own "
            "exclusions, subtractions, credits or different taxable amount or basis "
            "for these inputs may change the result. State tax may be overstated or understated."
        )
    elif taxed:
        parts.append(
            f"{', '.join(taxed)} reach {state} income at their federal taxable "
            f"amounts, through federal adjusted gross income. {state}'s own "
            "treatment of Social Security, pensions, IRA distributions and "
            "unemployment compensation (exclusions, subtractions, credits, or a "
            "different taxable amount or basis) was not applied, "
            "so state tax may be overstated or understated."
        )
    if (
        state == "ME"
        and engine == "graph"
        and ("taxable_pensions" in taxed or "taxable_ira_distributions" in taxed)
    ):
        parts.append(
            "Maine taxes the taxable pension or IRA income here without the Schedule 1S "
            "line 4 deduction, so tax may be too high. All Social Security received, "
            "taxable or not, reduces each recipient's nonmilitary pension deduction cap."
        )
    if relief:
        parts.append(
            relief
            + " The estimate leaves out this relief. Where it reduces tax, the state estimate is too high."
        )
    if untaxed_gross:
        parts.append(
            f"The part of {', '.join(untaxed_gross)} that is not federally "
            f"taxable does not reach {state} income; {state} may tax some of it, "
            "so state tax may be understated."
        )
    parts.append("Treat the state figures as provisional.")
    value = "not_included" if builds_own else "federal_treatment"
    return value, " ".join(parts)


def state_retirement_income_assumption(
    row: FactRow, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> Assumption | None:
    """Report retirement and unemployment income whose state treatment is not applied."""
    if not (row.state and row.year in (2024, 2025)):
        return None
    if OTSState(row.state) in NO_INCOME_TAX_STATES:
        return None
    applied = (
        _STATE_APPLIES_RETIREMENT_RULE.get(row.state, frozenset())
        if row.engine == "graph"
        else frozenset()
    )
    if row.state == "GA" and row.year == 2025 and row.engine == "graph":
        applied = frozenset(
            {
                "social_security_benefits",
                "taxable_ira_distributions",
                "taxable_pensions",
            }
        )
    taxed = [
        name
        for name in _RETIREMENT_INCOME_INPUTS
        if name not in applied and _positive_amount(inputs, name) > 0
    ]
    untaxed_gross = [
        gross
        for gross, taxable in _GROSS_AND_TAXABLE
        if _positive_amount(inputs, gross) > _positive_amount(inputs, taxable)
    ]
    if not (taxed or untaxed_gross):
        return None
    adjustment = {
        "OH": "retirement_income",
        "IL": "other_subtractions",
        "MI": "subtractions",
        "CA": "income_subtractions",
    }.get(row.state)
    if adjustment and supplied.get(adjustment) is not None:
        if row.state == "OH":
            taxed = [
                name
                for name in taxed
                if name not in ("taxable_pensions", "taxable_ira_distributions")
            ]
            if not taxed and not untaxed_gross:
                return None
        else:
            return Assumption(
                id=STATE_RETIREMENT_INCOME_ID,
                state=row.state,
                input_path=None,
                value="supplied_adjustment",
                text=f"The {row.state} estimate uses your {adjustment} total. Include any allowed state retirement subtraction there. The estimate does not determine it separately.",
            )
    value, text = _state_retirement_text(
        row.state, row.year, row.engine, taxed, untaxed_gross
    )
    return Assumption(
        id=STATE_RETIREMENT_INCOME_ID,
        state=row.state,
        input_path=None,
        value=value,
        text=text,
    )


_STATE_RETIREMENT_REFUSALS: dict[str, tuple[tuple[str, ...], str]] = {
    "NJ": (
        ("taxable_ira_distributions", "taxable_pensions"),
        (
            "NJ-1040 line 20a (taxable pensions, annuities and IRA withdrawals) has "
            "no input that carries them, and the New Jersey taxable amount can "
            "differ from the federal one, so New Jersey tax would leave the income "
            "out."
        ),
    ),
    "MS": (
        ("unemployment_compensation",),
        (
            "Form 80-105 builds Mississippi income from its own lines and taxes "
            "unemployment compensation (line 47), but tenforty carries it there "
            "only through schedule_1_income and state_facts.MS.taxable_other_income, "
            "so Mississippi tax would leave it out. Pass the unemployment in "
            "schedule_1_income and state_facts.MS.taxable_other_income instead."
        ),
    ),
}


def state_retirement_income_refusal(
    state: str | None, year: int, inputs: Mapping[str, object]
) -> str | None:
    """Say why a graph state return cannot carry a positive retirement input."""
    if state is None or year not in (2024, 2025):
        return None
    refusal = _STATE_RETIREMENT_REFUSALS.get(state)
    if refusal is None:
        return None
    names, reason = refusal
    positive = [name for name in names if _positive_amount(inputs, name) > 0]
    if not positive:
        return None
    amounts = ", ".join(f"{name}={inputs[name]!r}" for name in positive)
    return f"{state} {year} cannot take {amounts}: {reason}"


def va_social_security_conflict(
    state: str | None, inputs: Mapping[str, object], supplied: Mapping[str, object]
) -> str | None:
    """Say why Social Security in both social_security_benefits and VA facts conflicts."""
    if state != "VA" or not _positive_amount(inputs, "social_security_benefits"):
        return None
    taxable = supplied.get("taxable_social_security")
    if not _positive_amount(supplied, "taxable_social_security"):
        return None
    return (
        f"social_security_benefits={inputs['social_security_benefits']!r} and "
        f"state_facts.VA.taxable_social_security={taxable!r} both carry Social "
        "Security: taxable_social_security is the Social Security part of "
        "schedule_1_income, for returns that put taxable benefits there. Pass "
        "benefits once: as social_security_benefits (Form SSA-1099 box 5) with "
        "taxable_social_security=0 and no benefits in schedule_1_income, or "
        "only through schedule_1_income."
    )


@dataclass(frozen=True)
class BlindnessProvision:
    """A state's own provision for a blind filer or spouse that tenforty does not apply.

    ``texts`` gives the record text for each year whose state instructions were
    read (2024 and 2025, tests/fixtures/blind-filers/evidence.md). ``earlier`` is
    the text for 2018-2023, the OTS years, where OTS's own state template has a
    blindness line but the year's instructions were not read; None when
    tenforty computes no earlier year of the state. ``spouse_joint_only``: the
    spouse's blindness counts only on a joint return. ``federal_box``: the
    provision is the federal additional standard deduction itself, so a spouse's
    box on a separate return counts as the federal return counts it; otherwise a
    record raised by the spouse's box alone on a separate return is a possible
    omission that depends on the state's own rule for that spouse.
    """

    ident: str
    state: str
    value: str
    spouse_joint_only: bool
    texts: Mapping[int, str]
    earlier: str | None = None
    federal_box: bool = False

    def text(self, year: int) -> str | None:
        """Return the record text for ``year``, or None when the provision is not recorded."""
        if year in self.texts:
            return self.texts[year]
        if year < 2024:
            return self.earlier
        return None


def _per_year(template: str, amounts: Mapping[int, str]) -> dict[int, str]:
    return {year: template.format(amount=amount) for year, amount in amounts.items()}


_NOT_CHECKED = "The instructions for this year were not checked; "

BLINDNESS_PROVISIONS: tuple[BlindnessProvision, ...] = (
    BlindnessProvision(
        "ar.ar1000f.line_7a.blind_personal_credit_not_applied",
        "AR",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Arkansas's $29 personal tax credit for each blind filer or spouse "
            "(AR1000F line 7A) is not applied, so Arkansas tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "az.form_140.line_39.blind_exemption_not_applied",
        "AZ",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Arizona's $1,500 exemption for each blind filer or spouse (Form 140 "
            "box 9, line 39) is not applied, so Arizona tax can be overstated. On "
            "a separate return the spouse's exemption counts only if the spouse "
            "has no Arizona income and is not another taxpayer's dependent.",
        ),
    ),
    BlindnessProvision(
        "ca.form_540.line_8.blind_exemption_credit_not_applied",
        "CA",
        "not_applied",
        False,
        _per_year(
            "California's blind exemption credit ({amount} for each visually "
            "impaired filer or spouse, Form 540 line 8) is not applied, so "
            "California tax can be overstated. Exemption credits phase out at "
            "high federal AGI.",
            {2024: "$149", 2025: "$153"},
        ),
        earlier=(
            "California's blind exemption credit (Form 540 line 8 in the OTS "
            "template) is not applied, so California tax can be overstated. "
            + _NOT_CHECKED
            + "the credit amount is not stated here."
        ),
    ),
    BlindnessProvision(
        "co.dr_0104.line_4.deduction_addback_not_computed",
        "CO",
        "not_computed",
        False,
        dict.fromkeys(
            (2024, 2025),
            "The federal additional standard deduction for blindness reaches "
            "Colorado through federal taxable income (DR 0104 line 1). Colorado's "
            "line 4 addback, which adds back a federal deduction over $12,000 "
            "($16,000 married filing jointly) when federal AGI exceeds $300,000, "
            "is not computed, so Colorado tax can be understated if federal AGI "
            "exceeds $300,000.",
        ),
        federal_box=True,
    ),
    BlindnessProvision(
        "dc.d40.line_18.blind_standard_deduction_not_applied",
        "DC",
        "not_applied",
        False,
        _per_year(
            "The District's additional standard deduction for blindness "
            "({amount} per box; Schedule S Calculation G-1, D-40 line 18) is not "
            "applied, so DC tax can be overstated. On a separate return the "
            "spouse's box counts only if the spouse had no gross income, is not "
            "filing and cannot be claimed as a dependent.",
            {
                2024: "$1,950 single and head of household, $1,550 otherwise",
                2025: "$2,000 single and head of household, $1,600 otherwise",
            },
        ),
    ),
    BlindnessProvision(
        "de.pit_res.line_21.blind_standard_deduction_not_applied",
        "DE",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Delaware's $2,500 additional standard deduction for each blind box "
            "(PIT-RES line 21; only with the Delaware standard deduction) is not "
            "applied, so Delaware tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "hi.n11.line_25.disability_exemption_not_applied",
        "HI",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Hawaii's disability exemption for a blind filer or spouse ($7,000 "
            "each in place of that person's $1,144 personal exemption, Form N-11 "
            "line 25, with Form N-172 certification; with it no dependents' "
            "exemptions or age exemption for the disabled person are claimed, "
            "while a non-disabled spouse's amounts still count) is not applied "
            "unless dependent_exemptions gives the final line 25 total that "
            "includes it, so Hawaii tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "ia.ia_1040.line_8.blind_exemption_credit_not_applied",
        "IA",
        "not_applied",
        True,
        dict.fromkeys(
            (2024,),
            "The federal additional standard deduction for blindness reaches Iowa "
            "through federal taxable income (IA 1040 line 2). Iowa's $20 exemption "
            "credit for each blind filer or, on a joint return, spouse (Step 3 "
            "line b, line 8) is not applied, so Iowa tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "id.form_40.line_16.blind_standard_deduction_not_applied",
        "ID",
        "not_applied",
        True,
        _per_year(
            "Idaho's additional standard deduction for blindness ({amount} per "
            "box for a blind filer or, on a joint return, spouse; Form 40 line "
            "12b, Standard Deduction Worksheet line 5, line 16) is not applied, "
            "so Idaho tax can be overstated.",
            {
                2024: "$1,950 single and head of household, $1,550 otherwise",
                2025: "$2,000 single and head of household, $1,600 otherwise",
            },
        ),
    ),
    BlindnessProvision(
        "il.il_1040.line_10c.blind_exemption_not_applied",
        "IL",
        "not_applied",
        True,
        dict.fromkeys(
            (2024, 2025),
            "Illinois's $1,000 exemption for each legally blind filer or, on a "
            "joint return, spouse (IL-1040 line 10c) is not applied, so Illinois "
            "tax can be overstated. The whole line 10 allowance is zero above "
            "$500,000 ($250,000 unless married filing jointly) of federal AGI.",
        ),
    ),
    BlindnessProvision(
        "in.it40.schedule_3_line_4.blind_exemption_not_applied",
        "IN",
        "not_applied",
        True,
        dict.fromkeys(
            (2024, 2025),
            "Indiana's $1,000 exemption for each legally blind filer or, on a "
            "joint return, spouse (Schedule 3 line 4, IT-40 line 6) is not "
            "applied unless dependent_exemptions gives a Schedule 3 total that "
            "includes it, so Indiana tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "ks.k40.line_4.blind_standard_deduction_not_applied",
        "KS",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Kansas's standard deduction for people 65 or older or blind (K-40 "
            "line 4: $850 more per box for single and head of household, $700 for "
            "married filers) is not applied to the blind boxes, so Kansas tax can "
            "be overstated.",
        ),
    ),
    BlindnessProvision(
        "ky.form_740.blind_personal_tax_credit_not_applied",
        "KY",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Kentucky's $40 personal tax credit for each legally blind filer or "
            "spouse (Schedule ITC Section B, Form 740 line 17) is not applied, so "
            "Kentucky tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "la.it540.line_6.blind_exemption_not_applied",
        "LA",
        "not_applied",
        False,
        {
            2024: "Louisiana's additional exemption for a blind filer or spouse "
            "(IT-540 lines 6A and 6B, which set the tax table column) is not "
            "applied unless dependent_exemptions gives the full exemption dollar "
            "total, status base included, that includes it, so Louisiana tax can "
            "be overstated.",
        },
    ),
    BlindnessProvision(
        "ma.form_1.line_2d.blindness_exemption_not_applied",
        "MA",
        "not_applied",
        True,
        dict.fromkeys(
            (2024, 2025),
            "Massachusetts's $2,200 exemption for each legally blind filer or, on "
            "a joint return, spouse (Form 1 line 2d) is not applied, so "
            "Massachusetts tax can be overstated. Massachusetts defines legal "
            "blindness itself (20/200, or a field contracted to a 10-degree "
            "radius).",
        ),
        earlier=(
            "Massachusetts's blindness exemption (Form 1; a blindness line in the "
            "OTS template) is not applied, so Massachusetts tax can be "
            "overstated. " + _NOT_CHECKED + "the amount is not stated here."
        ),
    ),
    BlindnessProvision(
        "md.form_502.line_19.blind_exemption_not_applied",
        "MD",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Maryland's $1,000 exemption for each blind filer or spouse (Form 502 "
            "line 19, not reduced by the income phase-down) is not applied unless "
            "dependent_exemptions gives a line 19 total that includes it, so "
            "Maryland tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "mi.mi_1040.line_9b.special_exemption_not_applied",
        "MI",
        "not_applied",
        False,
        _per_year(
            "Michigan's special exemption for a blind filer or spouse ({amount} "
            "each, MI-1040 line 9b; one per person) is not applied, so Michigan "
            "tax can be overstated.",
            {2024: "$3,300", 2025: "$3,400"},
        ),
    ),
    BlindnessProvision(
        "mn.form_m1.line_4.blind_standard_deduction_not_applied",
        "MN",
        "not_applied",
        False,
        _per_year(
            "Minnesota's standard deduction table adds {amount} per blind box "
            "(Form M1 line 4); those boxes are not applied, so Minnesota tax can "
            "be overstated.",
            {
                2024: "$1,950 (single, head of household) or $1,550 (married)",
                2025: "$2,000 (single, head of household) or $1,550 (married)",
            },
        ),
    ),
    BlindnessProvision(
        "mo.mo_1040.line_14.blind_standard_deduction_not_applied",
        "MO",
        "not_applied",
        False,
        _per_year(
            "Missouri's additional standard deduction for blindness (MO-1040 line "
            "14: {amount} per box) is not applied, so Missouri tax can be "
            "overstated.",
            {
                2024: "$1,950 single and head of household, $1,550 otherwise",
                2025: "$2,000 single and head of household, $1,600 otherwise",
            },
        ),
    ),
    BlindnessProvision(
        "ms.form_80_105.line_8.blind_exemption_not_applied",
        "MS",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Mississippi's $1,500 additional exemption for each blind box (Form "
            "80-105 lines 8-10; halved on a separate return with the other "
            "exemptions) is not applied, so Mississippi tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "nd.nd_1.line_1b.federal_blind_deduction_not_applied",
        "ND",
        "not_applied",
        False,
        _per_year(
            "North Dakota starts from federal taxable income (Form ND-1 line 1b), "
            "which includes the federal additional standard deduction for "
            "blindness, but tenforty's ND-1 subtracts a standard deduction by "
            "filing status from federal AGI, so the blind amount ({amount} per "
            "box) is not applied and North Dakota tax can be overstated.",
            {
                2024: "$1,950 single and head of household, $1,550 otherwise",
                2025: "$2,000 single and head of household, $1,600 otherwise",
            },
        ),
        federal_box=True,
    ),
    BlindnessProvision(
        "ne.form_1040n.line_6.blind_standard_deduction_not_applied",
        "NE",
        "not_applied",
        False,
        _per_year(
            "Nebraska's standard deduction chart adds {amount} per blind box "
            "(Form 1040N line 2a, line 6); those boxes are not applied, so "
            "Nebraska tax can be overstated. On a separate return the spouse's "
            "box counts only if you can claim an exemption for the spouse.",
            {
                2024: "$1,950 (single, head of household) or $1,600 (married, "
                "qualifying surviving spouse)",
                2025: "$2,000 (single, head of household) or $1,650 (married, "
                "qualifying surviving spouse)",
            },
        ),
    ),
    BlindnessProvision(
        "nh.dp10.line_8.blind_exemption_not_applied",
        "NH",
        "not_applied",
        False,
        {
            2024: "New Hampshire's $1,200 exemption for each blind filer or "
            "spouse, at any age (Form DP-10 line 8), is not applied, and "
            "dependent_exemptions is refused for New Hampshire, so the interest "
            "and dividends tax can be overstated.",
        },
    ),
    BlindnessProvision(
        "nj.nj_1040.line_8.blind_exemption_not_applied",
        "NJ",
        "not_applied",
        True,
        dict.fromkeys(
            (2024, 2025),
            "New Jersey's $1,000 exemption for a blind or disabled filer or, on a "
            "joint return, spouse (NJ-1040 line 8) is not applied unless "
            "dependent_exemptions gives a line 13 total that includes it, so New "
            "Jersey tax can be overstated.",
        ),
        earlier=(
            "New Jersey's exemption for a blind or disabled filer or, on a joint "
            "return, spouse (NJ-1040; a blindness line in the OTS template) is not "
            "applied, so New Jersey tax can be overstated. "
            + _NOT_CHECKED
            + "the amount is not stated here."
        ),
    ),
    BlindnessProvision(
        "nm.pit_adj.line_13.blind_exemption_not_applied",
        "NM",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "The federal standard deduction, which includes the additional amount "
            "for blindness, reaches New Mexico on PIT-1 line 12. New Mexico's own "
            "exemption for a person 65 or older or blind (PIT-ADJ line 13, PIT-1 "
            "line 15: up to $8,000 per person, falling to $0 as federal AGI rises; "
            "one per person) is not applied, so New Mexico tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "ok.form_511.line_11.blind_exemption_not_applied",
        "OK",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Oklahoma's $1,000 additional exemption for each legally blind filer "
            "or spouse (Form 511 line 11) is not applied, so Oklahoma tax can be "
            "overstated.",
        ),
    ),
    BlindnessProvision(
        "or.or_40.line_17.blind_standard_deduction_not_applied",
        "OR",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Oregon's additional standard deduction for blindness (OR-40 lines "
            "17b and 17d: $1,200 per box single and head of household, $1,000 "
            "otherwise) is not applied, so Oregon tax can be overstated.",
        ),
    ),
    BlindnessProvision(
        "or.or_40.line_6.severe_disability_exemption_not_applied",
        "OR",
        "not_applied",
        False,
        _per_year(
            "Oregon's severe disability exemption credit ({amount} more for a "
            "permanently blind filer or spouse with a physician's letter, OR-40 "
            "lines 6a and 6b; none above $100,000 of federal AGI) is not applied, "
            "so Oregon tax can be overstated if the blindness is permanent.",
            {2024: "$249", 2025: "$256"},
        ),
    ),
    BlindnessProvision(
        "va.form_760.line_12.blind_exemption_not_applied",
        "VA",
        "not_applied",
        False,
        dict.fromkeys(
            (2024, 2025),
            "Virginia's $800 exemption for each filer or spouse blind for federal "
            "purposes (Form 760 Section B, line 12) is not applied, so Virginia "
            "tax can be overstated.",
        ),
        earlier=(
            "Virginia's exemption for a blind filer or spouse (Form 760; a "
            "blindness line in the OTS template) is not applied, so Virginia tax "
            "can be overstated. " + _NOT_CHECKED + "the amount is not stated here."
        ),
    ),
    BlindnessProvision(
        "vt.in111.line_4.blind_standard_deduction_not_applied",
        "VT",
        "not_applied",
        False,
        _per_year(
            "Vermont's standard deduction adds {amount} for each standard "
            "deduction box checked on the federal Form 1040, blind boxes included "
            "(IN-111 line 4); the blind boxes are not applied, so Vermont tax can "
            "be overstated.",
            {2024: "$1,200", 2025: "$1,250"},
        ),
    ),
    BlindnessProvision(
        "wi.form_1.line_15.blind_worker_transportation_credit_not_computed",
        "WI",
        "not_computed",
        True,
        dict.fromkeys(
            (2024, 2025),
            "Wisconsin's blind worker transportation services credit (Form 1 line "
            "15: 50% of a blind worker's home-to-work transportation expenses, at "
            "most $1,500 per person) depends on expenses tenforty has no input "
            "for, so it is not computed.",
        ),
    ),
)
"""Each state blindness provision that tenforty does not apply."""

BLINDNESS_NO_PROVISION: frozenset[tuple[str, int]] = frozenset(
    {
        (state, year)
        for state in ("AL", "CT", "GA", "NC", "NY", "OH", "PA", "RI", "WV")
        for year in (2024, 2025)
    }
    | {("LA", 2025), ("NH", 2025)}
    | {(state, 2023) for state in ("NC", "OH", "PA")}
    | {("NY", year) for year in range(2018, 2024)}
)
"""(state, year) whose instructions have no blindness provision: Louisiana
repealed its exemption for 2025, and New Hampshire repealed its interest and
dividends tax from 2025."""

BLINDNESS_THROUGH_FEDERAL: frozenset[tuple[str, int]] = frozenset(
    (state, year) for state in ("CO", "MT", "SC", "UT") for year in (2024, 2025)
)
"""(state, year) whose return reads a federal figure that already carries the
federal additional standard deduction for blindness and has no provision of its
own: federal taxable income (CO, MT, SC), or Utah's taxpayer credit base (TC-40
line 12)."""

BLINDNESS_APPLIED: frozenset[tuple[str, int]] = frozenset(
    {("ME", 2024), ("ME", 2025), ("IA", 2025)}
)
"""(state, year) whose own blindness provision tenforty applies: Maine's line 17
standard deduction counts the blind boxes (Form 1040ME lines 12b and 12d). Iowa counts them on line 8."""

BLINDNESS_NOT_RESEARCHED_ID = "state.blindness.provision_not_researched"
CO_ADDBACK_AGI_THRESHOLD = 300_000
"""DR 0104 line 4 applies only when federal AGI exceeds $300,000."""


def _blind_boxes(row: FactRow, inputs: Mapping[str, object], joint_only: bool) -> bool:
    if inputs.get("filer_blind"):
        return True
    if not inputs.get("spouse_blind"):
        return False
    if joint_only:
        return row.status == OTSFilingStatus.MARRIED_JOINT.value
    return row.status in (
        OTSFilingStatus.MARRIED_JOINT.value,
        OTSFilingStatus.MARRIED_SEPARATE.value,
    )


SEPARATE_SPOUSE_CAVEAT = (
    " Only the spouse's box is set on this separate return: the amount is "
    "missing only if the state's rules allow it for that spouse on a separate "
    "return, which the federal box alone does not establish."
)


def _with_separate_spouse_caveat(
    row: FactRow, inputs: Mapping[str, object], provision: BlindnessProvision
) -> str:
    text = provision.text(row.year) or ""
    spouse_only_separate = (
        row.status == OTSFilingStatus.MARRIED_SEPARATE.value
        and not inputs.get("filer_blind")
        and inputs.get("spouse_blind")
    )
    if spouse_only_separate and not provision.federal_box:
        return text + SEPARATE_SPOUSE_CAVEAT
    return text


def state_blindness_assumptions(
    row: FactRow, inputs: Mapping[str, object]
) -> list[Assumption]:
    """Record each state blindness provision the return does not apply.

    Apart from Maine's line 17 standard deduction (graph, 2024-2025), neither
    engine applies a state's own exemption, deduction or credit for a blind
    filer or spouse. A state with such a provision records each one; a
    state whose return reads a federal figure that carries the federal
    additional standard deduction takes it with that figure (Colorado also records its
    uncomputed line 4 addback where federal AGI can exceed $300,000, judged by
    the positive income inputs, an upper bound); a state whose instructions
    have no provision, or whose provision tenforty applies, records nothing;
    and a state not yet researched records that it was not.
    """
    if not (row.state and (inputs.get("filer_blind") or inputs.get("spouse_blind"))):
        return []
    if OTSState(row.state) in NO_INCOME_TAX_STATES:
        return []
    key = (row.state, row.year)
    if key in BLINDNESS_NO_PROVISION or key in BLINDNESS_APPLIED:
        return []
    provisions = [
        provision
        for provision in BLINDNESS_PROVISIONS
        if provision.state == row.state and provision.text(row.year) is not None
    ]
    if not provisions and key not in BLINDNESS_THROUGH_FEDERAL:
        return [
            Assumption(
                id=BLINDNESS_NOT_RESEARCHED_ID,
                state=row.state,
                input_path=None,
                value="not_researched",
                text=(
                    f"Whether {row.state} has its own exemption, deduction or credit "
                    f"for a blind filer or spouse for {row.year} was not researched; "
                    "this is a research gap, not a known omission, and tenforty "
                    "applies no state blindness provision. The federal additional standard "
                    "deduction for blindness reaches the state return only through "
                    "federal figures the state return reads."
                ),
            )
        ]
    records = []
    for provision in provisions:
        if not _blind_boxes(row, inputs, provision.spouse_joint_only):
            continue
        if provision.state == "CO" and (
            sum(_positive_income(inputs, name) for name in NIIT_INCOME_INPUTS)
            <= CO_ADDBACK_AGI_THRESHOLD
        ):
            continue
        records.append(
            Assumption(
                id=provision.ident,
                state=row.state,
                input_path=None,
                value=provision.value,
                text=_with_separate_spouse_caveat(row, inputs, provision),
            )
        )
    return records


FORM_8615_ID = "federal.form_8615.not_applied"
FORM_8615_THRESHOLD: Mapping[int, int] = {
    2018: 2_100,
    2019: 2_200,
    2020: 2_200,
    2021: 2_200,
    2022: 2_300,
    2023: 2_500,
    2024: 2_600,
    2025: 2_700,
}
"""Form 8615 condition 1, "more than $K of unearned income" (Instructions for
Form 8615, Who Must File, each year; tests/fixtures/claimable-dependent/evidence.md)."""

FORM_8615_UNEARNED_INPUTS: tuple[str, ...] = (
    "taxable_ira_distributions",
    "taxable_pensions",
    "unemployment_compensation",
    "taxable_interest",
    "ordinary_dividends",
    "rental_income",
    "schedule_1_income",
)
"""Inputs whose positive amounts count toward the Form 8615 screen, with the
positive net of the two capital gain inputs."""

FORM_8615_ELECTIVE_PARENT_RATE_YEARS = frozenset({2018, 2019})
"""Years whose Form 8615 taxes the child's net unearned income at the rates for
estates and trusts, or at the parent's rate by election, and whose Form 6251
suspends the special exemption limit for these children (Instructions for
Form 8615 (2019), p. 1; Instructions for Form 6251 (2019), p. 10)."""


def _form_8615_unearned_income(inputs: Mapping[str, object]) -> Fraction:
    """Sum the unearned-income inputs as the decimals the caller wrote."""
    gains = _decimal_amount(inputs, "short_term_capital_gains") + _decimal_amount(
        inputs, "long_term_capital_gains"
    )
    dividends = max(
        _decimal_amount(inputs, "ordinary_dividends"),
        _decimal_amount(inputs, "qualified_dividends"),
        Fraction(0),
    )
    others = sum(
        (
            max(_decimal_amount(inputs, name), Fraction(0))
            for name in FORM_8615_UNEARNED_INPUTS
            if name != "ordinary_dividends"
        ),
        Fraction(0),
    )
    return max(gains, Fraction(0)) + dividends + others


def _form_8615_effect(year: int) -> str:
    if year in FORM_8615_ELECTIVE_PARENT_RATE_YEARS:
        return (
            f"If it applies, part of the unearned income is taxed on Form 8615 "
            f"(for {year} at the rates for estates and trusts, or at the parent's "
            "rate if elected), so federal tax can be understated."
        )
    return (
        "If it applies, part of the unearned income is taxed at the parent's "
        "rate, and the child's AMT exemption can be limited (Form 6251), so "
        "federal tax can be understated."
    )


def form_8615_assumption(
    row: FactRow, inputs: Mapping[str, object]
) -> Assumption | None:
    """Report the uncomputed Form 8615 for a claimable filer with unearned income.

    Form 8615 applies to a child with more than the year's threshold of
    unearned income who must file a return, does not file jointly, has a
    living parent at year end, and at year end was under 18, or was 18 or a
    full-time student aged 19 to 23 whose earned income was not more than half
    of their support. tenforty has no input for an age under 65, support or
    the parent, so the
    record appears for a filer who can be claimed as a dependent, not filing
    jointly, whose unearned-income inputs pass the screen: positive interest,
    dividends (the larger of ordinary and qualified), rents and other Schedule
    1 income, plus the positive net of the capital gain inputs, summed exactly
    as written and compared strictly with the threshold. The screen is not the
    form's line 1: an offsetting loss or the kind of other income can change
    it. ``filer_65_or_older=True`` rules out the age condition and suppresses
    the record; no other supplied fact does. The return is not refused.
    """
    threshold = FORM_8615_THRESHOLD.get(row.year)
    if (
        threshold is None
        or not inputs.get("filer_claimable_as_dependent")
        or inputs.get("filer_65_or_older") is True
        or row.status == OTSFilingStatus.MARRIED_JOINT.value
    ):
        return None
    unearned = _form_8615_unearned_income(inputs)
    if unearned <= threshold:
        return None
    return Assumption(
        id=FORM_8615_ID,
        state=None,
        input_path=None,
        value="not_applied",
        text=(
            "Form 8615 (tax for certain children who have unearned income) is not "
            f"computed. The unearned-income inputs pass its screen of more than "
            f"${threshold:,} for {row.year} (here up to ${float(unearned):,.2f}, "
            "before any offsetting loss). Form 8615 applies only to a filer who "
            "must file a return, does not file jointly, has a parent alive at the "
            "end of the year, and at the end of the year was under 18, or was 18 "
            "or a full-time student aged 19 to 23 whose earned income was not "
            f"more than half of their support. {_form_8615_effect(row.year)} "
            "tenforty has no input for an age under 65, support or the parent's "
            "return."
        ),
    )


DEPENDENT_JOINT_RETURN_ID = "federal.dependent_filer.joint_return_with_tax"


def dependent_joint_return_assumption(
    row: FactRow, inputs: Mapping[str, object], federal_total_tax: float | None
) -> Assumption | None:
    """Report a joint return with tax whose filer or spouse is flagged claimable.

    A married person who files jointly can be claimed as a dependent only if
    the joint return is filed only to claim a refund of withheld income tax or
    estimated tax paid (Form 1040 instructions, Who Qualifies as Your
    Dependent), which a return that shows tax is not. The return is computed
    as the flags say.
    """
    if (
        row.status != OTSFilingStatus.MARRIED_JOINT.value
        or not (
            inputs.get("filer_claimable_as_dependent")
            or inputs.get("spouse_claimable_as_dependent")
        )
        or federal_total_tax is None
        or not federal_total_tax > 0
    ):
        return None
    return Assumption(
        id=DEPENDENT_JOINT_RETURN_ID,
        state=None,
        input_path=None,
        value="computed_as_flagged",
        text=(
            "This joint return shows tax, so neither spouse can normally be "
            "claimed as a dependent: a married person who files jointly can be "
            "claimed only if the joint return is filed only to claim a refund of "
            "withheld income tax or estimated tax paid. The return applies the "
            "Standard Deduction Worksheet for Dependents as "
            "filer_claimable_as_dependent and spouse_claimable_as_dependent say; "
            "check that someone can claim you or your spouse."
        ),
    )


CLAIMABLE_NOT_RESEARCHED_ID = "state.claimable_dependent.provision_not_researched"
CLAIMABLE_FOLLOWS_FEDERAL_ID = "state.claimable_dependent.follows_federal_figure"

CLAIMABLE_FEDERAL_FIGURES: Mapping[tuple[str, int], str] = {
    **{
        (state, year): "federal taxable income (Form 1040 line 15)"
        for state in ("CO", "MT", "SC")
        for year in (2024, 2025)
    },
    ("IA", 2024): "federal taxable income (Form 1040 line 15)",
    ("IA", 2025): "the deduction included in Form 1040 line 14",
    **{
        (state, year): "the federal standard or itemized deduction (Form 1040 line 12)"
        for state in ("NM", "UT")
        for year in (2024, 2025)
    },
}
"""(state, year) whose graph reads a federal figure that carries the worksheet's
limit, and that figure. Established from the specs: COForm104, IAIA1040,
MTForm2 and SCForm1040 import us_1040 L15; NMPIT1 and UTTC40 import L12Final."""

CLAIMABLE_FEDERAL_TAX_OR_ELECTION: Mapping[tuple[str, int], str] = {
    **{
        (state, year): "the federal income tax (Form 1040 line 22)"
        for state in ("MO", "OR")
        for year in (2024, 2025)
    },
    **{
        (state, year): "whether the federal return itemizes"
        for state in ("MA", "MD", "ME", "VA")
        for year in (2024, 2025)
    },
}
"""(state, year) whose graph has its own deduction but reads a federal figure
the worksheet can change: the federal tax (MO line 6 subtraction, OR line 9
federal tax subtraction) or the federal itemize election."""


def state_claimable_dependent_assumptions(
    row: FactRow, inputs: Mapping[str, object]
) -> list[Assumption]:
    """Record that a state's own rule for a claimable filer is not applied.

    No state provision for a filer (or joint spouse) who can be claimed as a
    dependent was researched. A state whose return reads federal taxable income
    or the federal deduction takes the worksheet's limit with it; every other
    taxing state applies none.
    """
    if not (
        row.state
        and (
            inputs.get("filer_claimable_as_dependent")
            or (
                inputs.get("spouse_claimable_as_dependent")
                and row.status == OTSFilingStatus.MARRIED_JOINT.value
            )
        )
    ):
        return []
    if OTSState(row.state) in NO_INCOME_TAX_STATES:
        return []
    key = (row.state, row.year)
    figure = CLAIMABLE_FEDERAL_FIGURES.get(key) if row.engine == "graph" else None
    if figure is not None:
        return [
            Assumption(
                id=CLAIMABLE_FOLLOWS_FEDERAL_ID,
                state=row.state,
                input_path=None,
                value="follows_federal",
                text=(
                    f"The {row.state} {row.year} return reads {figure}, which "
                    "carries the federal Standard Deduction Worksheet for "
                    f"Dependents. Whether {row.state} has its own rule for a filer "
                    "who can be claimed as a dependent was not researched, and "
                    "none is applied."
                ),
            )
        ]
    moved = (
        CLAIMABLE_FEDERAL_TAX_OR_ELECTION.get(key) if row.engine == "graph" else None
    )
    reach = (
        f" The federal limit reaches the state return only through {moved}."
        if moved is not None
        else ""
    )
    return [
        Assumption(
            id=CLAIMABLE_NOT_RESEARCHED_ID,
            state=row.state,
            input_path=None,
            value="not_researched",
            text=(
                f"Whether {row.state} has its own rule for a filer who can be "
                f"claimed as a dependent for {row.year} (for example a reduced "
                "standard deduction, personal exemption or credit) was not "
                "researched; this is a research gap, and tenforty applies none." + reach
            ),
        )
    ]


@dataclass(frozen=True)
class DefaultDecision:
    """The recorded category of one default.

    ``baseline``: an approved no-special-circumstances default, silent;
    ``override`` names the input that changes it, or None when the other case is
    an unsupported regime. ``required``: no default; the input must be supplied.
    ``transition``: a shipped default that is not acceptable long term, reported
    as an assumption until its input exists.
    """

    subject: str
    category: Literal["baseline", "required", "transition"]
    override: str | None
    note: str


def _generated_default_decisions() -> tuple[DefaultDecision, ...]:
    decisions = []
    for (state, name), rows in _DECLARED_FACTS.items():
        path = f"state_facts.{state}.{name}"
        fact = rows[-1][1]
        if fact.get("required_when"):
            decisions.append(
                DefaultDecision(
                    path,
                    "baseline",
                    path,
                    "Zero when no signal makes the amount required: "
                    + " ".join(
                        condition["description"] for condition in fact["required_when"]
                    ),
                )
            )
        elif all(policy["absence"] == "zero" for policy in fact["policies"]):
            decisions.append(
                DefaultDecision(
                    path, "baseline", path, "Zero when absent: no such amount."
                )
            )
        absences = {policy["absence"] for policy in fact["policies"]}
        if not fact.get("required_when") and absences <= {
            "baseline",
            "silent_baseline",
        }:
            decisions.append(
                DefaultDecision(path, "baseline", path, fact["description"])
            )
        for policy in fact["policies"]:
            absence = policy["absence"]
            if absence == "required":
                decisions.append(
                    DefaultDecision(path, "required", None, rows[-1][1]["description"])
                )
            elif absence in {"baseline", "silent_baseline"}:
                decisions.append(
                    DefaultDecision(
                        f"{path}:{policy['status']}",
                        "baseline",
                        path,
                        f"{policy['citation']}. {policy.get('uncommon_because', '')}".strip(),
                    )
                )
    return tuple(decisions)


DEFAULT_INVENTORY: tuple[DefaultDecision, ...] = (
    *_generated_default_decisions(),
    DefaultDecision(
        "state_facts.VA.taxable_social_security",
        "baseline",
        "state_facts.VA.taxable_social_security",
        "0 when absent: none of the exempt schedule_1_income is Social Security. "
        "Reported as va.age_deduction.no_social_security_in_exempt_income where "
        "it can lower an income-tested age deduction (review decision, "
        "2026-12-16).",
    ),
    DefaultDecision(
        "filer_65_or_older",
        "baseline",
        "filer_65_or_older",
        "Filer under 65 unless set.",
    ),
    DefaultDecision(
        "spouse_65_or_older",
        "baseline",
        "spouse_65_or_older",
        "Spouse under 65 unless set.",
    ),
    DefaultDecision(
        "filer_blind",
        "baseline",
        "filer_blind",
        "Filer not blind unless set.",
    ),
    DefaultDecision(
        "spouse_blind",
        "baseline",
        "spouse_blind",
        "Spouse not blind unless set.",
    ),
    *(
        DefaultDecision(
            ident,
            "transition",
            None,
            "Mike, 2026-12-24 (conductor rule): a blind filer's return is computed "
            "with the federal additional standard deduction; a state's own "
            "blindness provision that tenforty does not apply is reported, one "
            "record per provision, until the state applies it.",
        )
        for ident in dict.fromkeys(
            provision.ident for provision in BLINDNESS_PROVISIONS
        )
    ),
    DefaultDecision(
        BLINDNESS_NOT_RESEARCHED_ID,
        "transition",
        None,
        "Mike, 2026-12-24 (conductor rule): a blind filer's state return in a "
        "state whose blindness provisions were not researched reports that "
        "tenforty applies none of its own.",
    ),
    DefaultDecision(
        "full_year_resident",
        "baseline",
        None,
        "A full-year resident of the return's state; part-year and nonresident "
        "returns are not modelled.",
    ),
    DefaultDecision(
        "filer_claimable_as_dependent",
        "baseline",
        "filer_claimable_as_dependent",
        "Nobody can claim the filer as a dependent unless set.",
    ),
    DefaultDecision(
        "spouse_claimable_as_dependent",
        "baseline",
        "spouse_claimable_as_dependent",
        "Nobody can claim the spouse on a joint return as a dependent unless set.",
    ),
    DefaultDecision(
        FORM_8615_ID,
        "transition",
        None,
        "Mike, 2026-12-24 (conductor rule): a claimable filer's return is "
        "computed without Form 8615, whose age, support and parent conditions "
        "have no input, and reports it whenever unearned income is over the "
        "year's threshold.",
    ),
    DefaultDecision(
        DEPENDENT_JOINT_RETURN_ID,
        "transition",
        None,
        "Mike, 2026-12-24 (conductor rule): a joint return with tax and a "
        "claimable flag is computed as flagged and reports that the dependency "
        "claim is normally unavailable then.",
    ),
    DefaultDecision(
        CLAIMABLE_NOT_RESEARCHED_ID,
        "transition",
        None,
        "Mike, 2026-12-24 (conductor rule): a claimable filer's state return "
        "applies no state rule for dependent filers, which were not "
        "researched, and reports it.",
    ),
    DefaultDecision(
        CLAIMABLE_FOLLOWS_FEDERAL_ID,
        "transition",
        None,
        "Mike, 2026-12-24 (conductor rule): a claimable filer's state return "
        "that reads the federal deduction or taxable income takes the federal "
        "limit with it and reports that the state's own rule was not "
        "researched.",
    ),
    DefaultDecision(
        "tax_exempt_interest",
        "baseline",
        "tax_exempt_interest",
        "No tax-exempt interest unless set. It counts toward the EIC's "
        "investment income limit and is not added to state income, which is "
        "reported on state returns.",
    ),
    *(
        DefaultDecision(
            name,
            "required",
            None,
            "Separate filers with qualifying children need the section 32(d)(2) facts only if they can affect the credit.",
        )
        for name in (
            "apart_last_six_months",
            "separation_agreement_or_decree",
            "separate_homes_at_year_end",
        )
    ),
    DefaultDecision(
        "federal.schedule_eic.separate_parent",
        "transition",
        "apart_last_six_months",
        "Report the applicable section 32(d)(2) route or the unresolved eligibility question.",
    ),
    DefaultDecision(
        "va.schedule_adj.separate_federal_earnings",
        "transition",
        "eitc_eligible",
        "Allocate line 14 by the earnings used on this separate federal return.",
    ),
    DefaultDecision(
        "num_eitc_children",
        "required",
        None,
        "Mike, 2026-11-05 (AST-44): never inferred from num_dependents or the "
        "child tax credit count. Unset, federal_earned_income_credit is None "
        "(not determined) unless eitc_eligible is False; graph MO refuses.",
    ),
    DefaultDecision(
        "eitc_eligible",
        "required",
        None,
        "Mike, 2026-11-05 (AST-44, AST-48): the EIC conditions the inputs "
        "cannot show (all of Pub 596 Rule 11 for no child, SSN, not another "
        "taxpayer's qualifying child, ...). Unset, federal_earned_income_credit "
        "is None; graph MO and EIC derivatives and solves refuse.",
    ),
    DefaultDecision(
        LEGACY_ITEMIZED_ID,
        "transition",
        "federal_itemized",
        "Approved by Mike, 2026-11-05, as a compatibility exception for shipped "
        "behaviour, not an AMT default: each backend keeps its shipped AMT "
        "treatment of the deprecated itemized_deductions and reports it where "
        "applied. Owner: tenforty-75 under tenforty-nuc6. Removed in the first "
        "release after the NC, MD and ME itemized slices and the OTS AZ/CA/NY "
        "Schedule A follow-ups land.",
    ),
    DefaultDecision(
        RETIREMENT_DISTRIBUTIONS_ID,
        "transition",
        None,
        "Take taxable IRA and pension distributions as owing no additional tax "
        "(early distribution, Form 5329) on 2024-2025 returns, and report it "
        "whenever either taxable amount is positive, until inputs for the "
        "distribution code and Form 5329 exist.",
    ),
    DefaultDecision(
        STATE_RETIREMENT_INCOME_ID,
        "transition",
        None,
        "Design brief 2026-12-24 (retirement income): state retirement-income "
        "provisions are not researched in the first tier; a served state that "
        "does not demonstrably apply the rule from a federal line reports this "
        "record whenever a new retirement or unemployment input is positive.",
    ),
    DefaultDecision(
        FEDERAL_MEDICARE_WAGES_ID,
        "transition",
        None,
        "Take W-2 box 5 Medicare wages equal to box 1 (w2_income) for Form "
        "8959 Additional Medicare Tax on 2024-2025 returns, and report the "
        "assumption whenever w2_income > 0 until a separate Medicare wages "
        "input is exposed.",
    ),
    DefaultDecision(
        JOINT_SCHEDULE_SE_ID,
        "transition",
        None,
        "Mike, 2026-12-24: a Married/Joint return files one Schedule SE for "
        "the household (all self-employment income one spouse's, all wages the "
        "other's); reported wherever net earnings reach $400, from which a "
        "different split can change the tax, until per-spouse inputs exist.",
    ),
    DefaultDecision(
        SPOUSE_ELIGIBILITY_ID,
        "transition",
        None,
        "Report the spouse income, filing and dependency conditions when a separate "
        "return uses the spouse's age or blindness in the standard deduction.",
    ),
    DefaultDecision(
        QBI_LOSS_CARRYFORWARD_ID,
        "transition",
        None,
        "Report every qualified business net loss because the Form 8995 line 16 "
        "carryforward to next year is not tracked.",
    ),
    DefaultDecision(
        CTC_QUALIFYING_CHILDREN_ID,
        "transition",
        "num_ctc_dependents",
        "Keep the shipped numeric default that treats omitted "
        "num_ctc_dependents as all num_dependents qualifying children for "
        "Schedule 8812 line 4 (2023-2025) and state child deductions or "
        "credits that follow it, and report the assumption whenever "
        "num_dependents > 0 and num_ctc_dependents is omitted.",
    ),
    DefaultDecision(
        PA_JOINT_CLASSES_ID,
        "transition",
        None,
        "Conductor decision 2026-11-07, following Mike's MA one-earner "
        "precedent: no refusal, since household totals cannot reveal a split; "
        "reported on OTS and graph PA joint returns with a business, gain or "
        "rental amount until "
        "per-spouse PA class inputs (tenforty-s48h.75) exist.",
    ),
    DefaultDecision(
        PA_FEDERAL_WAGES_ID,
        "transition",
        "state_facts.PA.state_wages",
        "Review decision, 2026-12-16 (PR #528): federal box 1 wages leave out PA-taxable "
        "elective deferrals; reported on OTS and graph PA returns with wages "
        "while W-2 box 16 (state_wages) is not supplied.",
    ),
    DefaultDecision(
        "state_facts.PA.state_wages",
        "baseline",
        "state_facts.PA.state_wages",
        f"w2_income (box 1) when absent, reported as {PA_FEDERAL_WAGES_ID} on a "
        "return with wages (review decision, 2026-12-16).",
    ),
    DefaultDecision(
        PA_FEDERAL_GAINS_ID,
        "transition",
        None,
        "Review decision, 2026-12-16 (PR #528): the federal gains are used as given; "
        "reported on OTS and graph PA returns with a nonzero gain or loss until "
        "PA Schedule D inputs exist.",
    ),
    DefaultDecision(
        PA_MARRIED_TABLE_ID,
        "transition",
        "state_facts.PA.separated_from_spouse",
        "Review decision, 2026-12-16 (PR #528): absent the separation fact, a Married/Sep "
        "return uses Schedule SP Table 2, reported where the spouse's income "
        "is supplied.",
    ),
    DefaultDecision(
        PA_DEPENDENTS_ARE_CHILDREN_ID,
        "transition",
        None,
        "Review decision, 2026-12-16 (PR #528): num_dependents is taken as the "
        "dependent children on Schedule SP line 19b; reported on graph PA "
        "returns where the dependents raise the forgiveness above what no "
        "dependent children would give (review decision, 2026-12-18), since a "
        "dependent parent or other relative would overstate forgiveness.",
    ),
    DefaultDecision(
        "state_facts.PA.separated_from_spouse",
        "baseline",
        "state_facts.PA.separated_from_spouse",
        f"False (married Table 2) when absent, reported as {PA_MARRIED_TABLE_ID} "
        "where it can change the credit (review decision, 2026-12-16).",
    ),
    DefaultDecision(
        NJ_AGE_65_ID,
        "transition",
        None,
        "Coordinator decision 2026-11-25 (astra review of r91.20): no refusal, "
        "since the flag carries no birth date and the January 1 case is rare; "
        "reported on OTS and graph NJ returns where an age flag reaches line 7, "
        "until a birth-year input exists.",
    ),
    DefaultDecision(
        NJ_PROPERTY_TAX_ID,
        "transition",
        "state_facts.NJ.property_tax_deduction",
        "Graph NJ admission, 2026-12-16 (tenforty-b72.38): homeowners and "
        "tenants who deduct and filers who take the credit or are ineligible "
        "are all common, so the zero deduction OTS also computes is reported "
        "on every graph NJ return that does not supply the prepared line 41.",
    ),
    DefaultDecision(
        NJ_FEDERAL_WAGES_ID,
        "transition",
        "state_facts.NJ.state_wages",
        "Review decision, 2026-12-16: federal box 1 wages leave out "
        "NJ-taxable retirement contributions other than 401(k) and cafeteria "
        "plan amounts; reported on OTS and graph NJ returns with wages while "
        "W-2 box 16 (state_wages) is not supplied.",
    ),
    DefaultDecision(
        "state_facts.NJ.state_wages",
        "baseline",
        "state_facts.NJ.state_wages",
        f"w2_income (box 1) when absent, reported as {NJ_FEDERAL_WAGES_ID} on a "
        "return with wages (review decision, 2026-12-16).",
    ),
    DefaultDecision(
        NJ_FEDERAL_GAINS_ID,
        "transition",
        None,
        "Review decision, 2026-12-16: the federal gains are used as "
        "given, though New Jersey allows no capital loss carryover; reported on "
        "OTS and graph NJ returns with a nonzero gain or loss until Schedule "
        "NJ-DOP inputs exist.",
    ),
    DefaultDecision(
        NY_414H_ID,
        "transition",
        f"state_facts.NY.{NY_414H_FACT}",
        "Review decision, 2026-12-16: 414(h) contributions are common among New "
        "York public employees and invisible in the federal return, but most "
        "wage earners have none; no refusal, and reported on every NY return "
        "with wages that does not supply the graph fact (OTS has no input).",
    ),
    DefaultDecision(
        NY_CITY_TAX_ID,
        "transition",
        None,
        "Review decision, 2026-12-16: city resident tax is not computed on "
        "either backend; reported on every NY return until a residence fact "
        "and the city computation exist (tenforty-s48h.96).",
    ),
    DefaultDecision(
        RENTAL_QBI_ID,
        "transition",
        None,
        "OTS 2018-2023 computes no QBI deduction (tenforty-nt4h), so a rental is "
        "treated as not qualified; reported on every such return with a nonzero "
        "rental_income until Form 8995 is orchestrated there.",
    ),
    DefaultDecision(
        OTS_DEPENDENT_CREDITS_ID,
        "transition",
        None,
        "Mike, 2026-12-24: OTS 2018-2022 applies neither dependent credit; "
        "reported on every such return with num_dependents > 0 rather than "
        "refused or computed, since num_dependents also feeds state returns.",
    ),
    DefaultDecision(
        OTS_ITEMIZED_ELECTION_ID,
        "transition",
        None,
        "Mike, 2026-12-24: OTS 2018-2019 cannot force Schedule A; reported "
        "where 'Itemized' was passed and the program took the standard "
        "deduction, rather than refused.",
    ),
    DefaultDecision(
        OTS_NIIT_ID,
        "transition",
        None,
        "Mike, 2026-12-24: OTS 2018-2023 computes no Form 8960; reported where "
        "an investment input is positive and the positive income inputs exceed "
        "the IRC 1411(b) threshold, rather than refused or computed.",
    ),
    DefaultDecision(
        OTS_ADDITIONAL_MEDICARE_ID,
        "transition",
        None,
        "Mike, 2026-12-24: OTS 2018-2023 computes no Form 8959; reported where "
        "w2_income exceeds the filing status's threshold, rather than refused "
        "or computed.",
    ),
    DefaultDecision(
        MA_FEDERAL_WAGES_ID,
        "transition",
        "state_facts.MA.state_wages",
        "Review decision, 2026-12-16 (PR #531): federal box 1 wages leave out "
        "Massachusetts public employees' pension contributions; reported on OTS "
        "and graph MA returns with wages while W-2 box 16 (state_wages) is not "
        "supplied, matching NJ and PA.",
    ),
    DefaultDecision(
        CA_FEDERAL_WAGES_ID,
        "transition",
        "state_facts.CA.state_wages",
        "Review decision, 2026-12-17 (PR #525): federal box 1 wages leave out "
        "health savings account contributions California taxes; reported on OTS "
        "and graph CA returns with wages while W-2 box 16 (state_wages) is not "
        "supplied.",
    ),
    DefaultDecision(
        CA_US_INTEREST_ID,
        "transition",
        None,
        "Review decision, 2026-12-17 (PR #525): no input separates interest on "
        "U.S. obligations from taxable_interest, so it is taxed and reported on "
        "2024-2025 OTS and graph CA returns with taxable_interest; on graph, "
        "state_facts.CA.income_subtractions settles it (PR #530, "
        "tenforty-s48h.91).",
    ),
    DefaultDecision(
        CA_NET_OF_ENTERED_ID,
        "transition",
        None,
        "Review decision, 2026-12-18 (PR #530): a supplied Schedule CA column "
        "total is read net of the amounts tenforty enters itself in that column; "
        "reported on graph CA returns where both are nonzero, since an overlap "
        "cannot be detected.",
    ),
    DefaultDecision(
        CA_AMT_ID,
        "transition",
        "state_facts.CA.alternative_minimum_tax",
        "Review decision, 2026-12-17 (PR #525): Schedule P is not computed "
        "(tenforty-s48h.86); line 61 is 0 unless supplied, reported on graph CA "
        "returns that itemize on California without the fact.",
    ),
    DefaultDecision(
        AZ_US_INTEREST_ID,
        "transition",
        None,
        "Review decision, 2026-12-17 (PR #524): no input separates interest on "
        "U.S. obligations from taxable_interest or ordinary_dividends, so it is "
        "taxed and reported on 2024-2025 OTS and graph AZ returns with interest "
        "or dividends until an input exists (tenforty-s48h.91).",
    ),
    DefaultDecision(
        IL_NET_OF_ENTERED_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: a supplied IL-1040 line 7 amount is read "
        "net of the exempt parts of tax_exempt_interest and schedule_1_income "
        "tenforty subtracts itself; reported on graph IL returns where both are "
        "nonzero, since an overlap cannot be detected (as MI's line 31).",
    ),
    DefaultDecision(
        MI_US_INTEREST_ID,
        "transition",
        "state_facts.MI.subtractions",
        "Review decision, 2026-12-18: no input separates income from U.S. "
        "obligations inside taxable_interest or ordinary_dividends, so it is "
        "taxed and reported on 2024-2025 graph MI returns with interest or "
        "dividends while state_facts.MI.subtractions, which settles it, is "
        "absent (tenforty-s48h.91).",
    ),
    DefaultDecision(
        MI_NET_OF_ENTERED_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: a supplied Schedule 1 line 31 total is "
        "read net of the exempt part of schedule_1_income tenforty subtracts "
        "itself; reported on graph MI returns where both are nonzero, since an "
        "overlap cannot be detected (as CA's column totals).",
    ),
    DefaultDecision(
        MI_CITY_TAX_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: Michigan city income tax is a separate "
        "city return and is not computed; reported on every graph MI return, "
        "as New York reports its city tax, until a residence fact and the city "
        "computation exist.",
    ),
    DefaultDecision(
        OR_US_INTEREST_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: no input separates income from U.S. "
        "obligations inside taxable_interest or ordinary_dividends (Schedule "
        "OR-ASC code 315), so it is taxed and reported on 2024-2025 OR returns "
        "with interest or dividends and Oregon tax (tenforty-s48h.91).",
    ),
    DefaultDecision(
        OR_LOCAL_TAX_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: the Metro Supportive Housing Services and "
        "Multnomah County Preschool for All income taxes are separate returns "
        "and are not computed; reported on graph OR returns whose Oregon "
        "taxable income passes their $125,000 or $200,000 threshold, the only "
        "returns that can owe them.",
    ),
    DefaultDecision(
        OR_SPOUSE_ELIGIBILITY_ID,
        "transition",
        None,
        "Report the IRC section 151(b) conditions when Oregon takes the "
        "additional standard deduction for a separate filer's spouse.",
    ),
    DefaultDecision(
        OR_ITEMIZED_ID,
        "transition",
        "state_facts.OR.itemized_deductions",
        "The maintainer, 2026-12-18: state_facts.OR.itemized_deductions is "
        "required with federal itemized expenses unless standard_or_itemized "
        "is 'Standard'. On such a forced-standard return without the fact, "
        "Oregon takes its standard deduction, reported where the federal "
        "itemized total exceeds it.",
    ),
    DefaultDecision(
        OR_OTS_OTHER_INCOME_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: OTS Oregon taxes all of "
        "schedule_1_income and accepts no state facts; reported on OTS OR "
        "returns with schedule_1_income. Graph requires taxable_other_income.",
    ),
    DefaultDecision(
        OR_OTS_ITEMIZED_ID,
        "transition",
        None,
        "Review decision, 2026-12-18: the OTS Oregon map passes no Schedule "
        "OR-A amount; reported on OTS OR returns whose federal itemized amount "
        "exceeds the Oregon standard deduction.",
    ),
    DefaultDecision(
        ME_DEPENDENT_CREDIT_ID,
        "transition",
        "num_dependents",
        "Review decision, 2026-12-18: num_dependents gives the Maine dependent "
        "exemption tax credit, which is refundable for residents and so not in "
        "state_total_tax (net tax); reported on graph ME returns with "
        "dependents, not computed (2025 needs each dependent's age).",
    ),
    DefaultDecision(
        ME_SEPARATE_SPOUSE_EXEMPTION_ID,
        "transition",
        "dependent_exemptions",
        "Review decision, 2026-12-25: a Maine married-filing-separately return "
        "with a spouse box takes it on line 17 while line 13 keeps one exemption; "
        "the default count is the owner's decision, so the omitted spouse "
        "exemption is reported until dependent_exemptions supplies it.",
    ),
    *(
        DefaultDecision(
            f"{state.lower()}.earned_income_credit.not_included",
            "transition",
            "eitc_eligible",
            f"{form} lists the refundable earned income credit after the reported tax. "
            "Report when federal credit is positive or could apply with dependents.",
        )
        for state, (form, *_) in _STATE_EIC_LINES.items()
    ),
    DefaultDecision(
        ME_EARNED_INCOME_CREDIT_ID,
        "transition",
        "eitc_eligible",
        "Review decision, 2026-12-18: the Maine earned income tax credit is "
        "refundable for residents and so not in state_total_tax (net tax); "
        "reported on stated eligibility or a possible undetermined credit with dependents.",
    ),
    DefaultDecision(
        NC_US_INTEREST_ID,
        "transition",
        None,
        "Review decision, 2026-12-18 (tenforty-s48h.95): no input separates "
        "interest on U.S. obligations from taxable_interest or "
        "ordinary_dividends, so it is taxed and reported on 2023-2025 OTS and "
        "graph NC returns with interest or dividends until an input exists "
        "(tenforty-s48h.91).",
    ),
    *(
        DefaultDecision(
            ident,
            "transition",
            None,
            "Review decision, 2026-12-19 (tenforty-s48h.131 follow-up, approved "
            "by the maintainer): the OTS map has no input for the spouse's "
            "deduction choice, so OTS takes the larger (CA, NY) or the standard "
            "deduction (AZ) on every married-filing-separately return; reported "
            "on every OTS Married/Sep return in that state.",
        )
        for ident in OTS_SEPARATE_SPOUSE_IDS.values()
    ),
    DefaultDecision(
        NC_OTS_SEPARATE_STANDARD_ID,
        "transition",
        None,
        "Review decision, 2026-12-19 (tenforty-nbkr): the OTS NC_D400 map has "
        "no input for the spouse's itemizing, so OTS gives every married-filing-"
        "separately return the N.C. standard deduction; reported on every OTS "
        "NC Married/Sep return. The graph requires "
        "state_facts.NC.spouse_claims_itemized_deductions instead.",
    ),
    DefaultDecision(
        NC_OTS_OTHER_INCOME_ID,
        "transition",
        None,
        "Review decision, 2026-12-18 (tenforty-s48h.95): the OTS NC_D400 map "
        "takes no Schedule S deduction, so all of schedule_1_income is taxed; "
        "reported on OTS NC returns with schedule_1_income. The graph requires "
        "state_facts.NC.taxable_other_income instead.",
    ),
    DefaultDecision(
        MA_US_INTEREST_ID,
        "transition",
        None,
        "Review decision, 2026-12-17 (PR #531): no input separates interest on "
        "U.S. obligations from taxable_interest, so it is taxed and reported on "
        "2024-2025 OTS and graph MA returns with taxable_interest until an input "
        "exists (tenforty-s48h.91).",
    ),
    DefaultDecision(
        "state_facts.MA.state_wages",
        "baseline",
        "state_facts.MA.state_wages",
        f"w2_income (box 1) when absent, reported as {MA_FEDERAL_WAGES_ID} on a "
        "return with wages (review decision, 2026-12-16).",
    ),
    DefaultDecision(
        MA_RENTAL_DEDUCTION_ID,
        "transition",
        "state_facts.MA.rent_paid",
        "Review decision, 2026-12-16 (PR #531): renters and owners are both "
        "common, so the zero rental deduction is reported on every OTS MA return "
        "and every graph MA return without rent_paid, as NJ reports its "
        "property tax deduction.",
    ),
    DefaultDecision(
        "state_facts.MA.rent_paid",
        "baseline",
        "state_facts.MA.rent_paid",
        f"No rent when absent, reported as {MA_RENTAL_DEDUCTION_ID} "
        "(review decision, 2026-12-16).",
    ),
    DefaultDecision(
        MA_CHARITABLE_ID,
        "transition",
        "state_facts.MA.charitable_deduction",
        "Review decision, 2026-12-16 (PR #531): no charitable deduction when "
        "absent; reported on 2024-2025 OTS and graph MA returns with a federal "
        "itemized amount, which suggests contributions the inputs cannot identify.",
    ),
    DefaultDecision(
        "state_facts.MA.charitable_deduction",
        "baseline",
        "state_facts.MA.charitable_deduction",
        f"Zero when absent, reported as {MA_CHARITABLE_ID} on a return with a "
        "federal itemized amount (review decision, 2026-12-16).",
    ),
    DefaultDecision(
        "ma.form_1.line_11.one_earner",
        "transition",
        None,
        "Shipped in #425 on OTS and in the graph spec; reported on every MA joint "
        "return that does not split self-employment income and covered wages by "
        "spouse (graph, 2024-2025), until per-spouse wages (tenforty-r6ap) exist.",
    ),
)


@dataclass(frozen=True)
class FactRow:
    """The projection inputs of one requested return."""

    year: int
    state: str | None
    status: str
    engine: Engine | None


def normalize(state_facts: object) -> dict[str, StateFacts]:
    """Phase 1: registered concrete models with distinct states, keyed by state."""
    if state_facts is None:
        return {}
    models = state_facts if isinstance(state_facts, tuple) else (state_facts,)
    by_state: dict[str, StateFacts] = {}
    for model in models:
        if type(model) is not MODELS.get(getattr(model, "state", None)):
            raise ValueError(
                f"state_facts takes the registered models in tenforty.state_facts "
                f"({', '.join(sorted(MODELS))}), not {model!r}"
            )
        if model.state in by_state:
            raise ValueError(
                f"state_facts models must be for distinct states; {model.state} "
                "appears twice"
            )
        by_state[model.state] = model
    return by_state


def _descriptor(state: str, name: str, year: int | None = None) -> FactDescriptor:
    if year is not None and (state, name) in _DECLARED_FACTS:
        rows = [entry for entry in _DECLARED_FACTS[state, name] if entry[0] == year]
        if rows:
            descriptor = _manifest_descriptor(state, name, rows)
            return replace(
                descriptor,
                years=tuple(year for year, _ in _DECLARED_FACTS[state, name]),
            )
    return next(d for d in _DESCRIPTORS if d.state == state and d.name == name)


def check_projection(models: dict[str, StateFacts], rows: Sequence[FactRow]) -> None:
    """Phase 2: discriminator, per-field existence and the strict year rule."""
    for state, model in models.items():
        matching = [row for row in rows if row.state == state]
        if not matching:
            raise UnsupportedInputError(
                f"state_facts has a model for {state}, but no requested return is "
                f"for {state}."
            )
        for name in model.supplied():
            descriptor = _descriptor(state, name)
            bad_years = sorted(
                {row.year for row in matching if row.year not in descriptor.years}
            )
            if bad_years:
                raise UnsupportedInputError(
                    f"{descriptor.input_path} exists for "
                    f"{', '.join(map(str, descriptor.years))}, not "
                    f"{', '.join(map(str, bad_years))}.",
                    code="unsupported_input",
                    identifier=descriptor.input_path,
                )
            if not any(
                row.status in _descriptor(state, name, row.year).statuses
                for row in matching
            ):
                raise UnsupportedInputError(
                    f"{descriptor.input_path} applies only to "
                    f"{', '.join(descriptor.statuses)} returns; no requested {state} "
                    "return has that filing status.",
                    code="unsupported_input",
                    identifier=descriptor.input_path,
                )


def _active(model: StateFacts | None, row: FactRow) -> Iterable[FactDescriptor]:
    if model is None or row.state != model.state:
        return ()
    return (
        descriptor
        for name in model.supplied()
        if row.status
        in (descriptor := _descriptor(model.state, name, row.year)).statuses
    )


def active_facts(model: StateFacts | None, row: FactRow) -> dict[str, object]:
    """Return the supplied fields that apply to this row (projection rule)."""
    if model is None:
        return {}
    return {d.name: getattr(model, d.name) for d in _active(model, row)}


def check_capability(
    models: dict[str, StateFacts],
    rows: Sequence[FactRow],
    wired: dict[tuple[str, str], tuple[frozenset | None, str | None]],
) -> None:
    """Phase 4: every active field is computed, at its value, on its row's engine.

    The error names another backend only if that backend computes this value;
    when none does, it says so and names the pending work.
    """
    for row in rows:
        model = models.get(row.state or "")
        for declared in _active(model, row):
            descriptor = _with_support(declared, wired)
            value = getattr(model, descriptor.name)
            if descriptor.computes(row.engine, value):
                continue
            requested = f"{descriptor.input_path}={value!r}"
            where = f"{row.year} {row.state} {row.status}"
            if row.engine not in descriptor.honoured_by:
                problem = (
                    f"The {row.engine} backend does not take {requested} ({where})"
                )
            else:
                problem = (
                    f"{requested} is not yet computed by the {row.engine} backend "
                    f"({where})"
                )
            others = [e for e in descriptor.engines_computing(value) if e != row.engine]
            if others:
                remedy = " or ".join(_backend_remedy(e, row) for e in others) + " does"
            else:
                remedy = "no backend computes it yet" + (
                    f" ({descriptor.pending})" if descriptor.pending else ""
                )
            raise UnsupportedInputError(
                f"{problem}; {remedy}. Facts never change which backend computes "
                "a return."
            )


def _backend_remedy(engine: Engine, row: FactRow) -> str:
    if engine == "graph" and not graph_state_in_scope(
        OTSState(row.state) if row.state else None, row.year
    ):
        return "backend='graph' with allow_unvalidated=True"
    return f"backend={engine!r}"


def check_required(models: dict[str, StateFacts], rows: Sequence[FactRow]) -> None:
    """Phase 4b: every row has each fact its engine, state, year and status need."""
    for row in rows:
        model = models.get(row.state or "")
        supplied = {} if model is None else model.model_dump()
        require_facts_for(row, supplied)


def require_facts_for(row: FactRow, supplied: Mapping[str, object]) -> None:
    """Raise if ``row`` lacks a fact its engine requires; ``supplied`` maps names.

    The one rule behind ``check_required`` and the graph backend's own entry
    points, so a direct backend call cannot compute a return without a fact the
    public API requires.
    """
    form = jurisdiction_form(row.year, row.state) if row.engine == "graph" else None
    if form is not None:
        missing = [
            fact
            for fact in form["facts"]
            if fact["kind"] == "state"
            and _status_absence(fact, row.status) == "required"
            and supplied.get(fact["field"]) is None
        ]
        if missing:
            first = missing[0]
            if len(missing) == 1:
                remedy = f"{first['field']}=" + (
                    "True) or =False. "
                    if first["unit"] == "Bool"
                    else f"{_placeholder(first['unit'])}). "
                )
                need = f"need {first['field']}, which has no default: pass "
            else:
                remedy = (
                    ", ".join(
                        f"{fact['field']}={_placeholder(fact['unit'])}"
                        for fact in missing
                    )
                    + "). "
                )
                need = (
                    "need "
                    + " and ".join(fact["field"] for fact in missing)
                    + ", which have no default: pass "
                )
            raise UnsupportedInputError(
                f"{row.state} {row.status} returns on the {row.engine} backend "
                + need
                + f"state_facts=tenforty.state_facts.{row.state}("
                + remedy
                + first["description"],
                code="required_fact",
                identifier=f"state_facts.{row.state}.{first['field']}",
                details={"status": row.status},
            )
        return
    for descriptor in _DESCRIPTORS:
        if (
            descriptor.state == row.state
            and row.year in descriptor.years
            and row.status in descriptor.statuses
            and (
                descriptor.required_statuses is None
                or row.status in descriptor.required_statuses
            )
            and row.engine in descriptor.required_by
            and supplied.get(descriptor.name) is None
        ):
            raise UnsupportedInputError(
                f"{row.state} {row.status} returns on the {row.engine} backend "
                f"need {descriptor.name}, which has no default: pass "
                f"state_facts=tenforty.state_facts.{row.state}("
                f"{descriptor.name}="
                + (
                    "True) or =False. "
                    if descriptor.value_type == "boolean"
                    else "<actual whole-dollar amount>). "
                )
                + descriptor.description
            )


def _status_absence(fact: Mapping[str, object], status: str) -> object:
    return next(
        (
            policy.get("absence")
            for policy in fact["policies"]
            if policy["status"] == status
        ),
        None,
    )


def _placeholder(unit: object) -> str:
    if unit == "Bool":
        return "<True or False>"
    if unit == "Count":
        return "<whole number>"
    return "<actual whole-dollar amount>"


def _eitc_determined(inputs: Mapping[str, object]) -> bool:
    eligible = inputs.get("eitc_eligible")
    return eligible is False or (
        eligible is True and inputs.get("num_eitc_children") is not None
    )


def _report_condition_holds(
    condition: Mapping[str, object],
    fields: Mapping[str, tuple[str, ...]],
    inputs: Mapping[str, object],
    present: frozenset[str],
    supplied: Mapping[str, object],
) -> bool:
    ((kind, operand),) = condition.items()

    def holds(inner: object) -> bool:
        return _report_condition_holds(inner, fields, inputs, present, supplied)

    if kind == "always":
        return True
    if kind == "forced_itemized":
        return inputs.get("standard_or_itemized") == "Itemized"
    if kind == "all":
        return all(holds(item) for item in operand)
    if kind == "any":
        return any(holds(item) for item in operand)
    if kind == "not":
        return not holds(operand)
    if kind == "nonzero":
        return bool(inputs.get(fields[operand["concept"]][0]))
    if kind == "positive":
        value = inputs.get(fields[operand["concept"]][0])
        return (
            isinstance(value, (int, float))
            and not isinstance(value, bool)
            and value > 0
        )
    if kind == "present":
        field = fields[operand][0]
        return field in present and inputs.get(field) is not None
    if kind == "state_true":
        return supplied.get(operand) is True
    return supplied.get(operand) is not None


def recorded_assumptions(
    row: FactRow,
    supplied: Mapping[str, object],
    inputs: Mapping[str, object] | None = None,
    reported_lines: tuple[str, ...] = (),
    present: frozenset[str] = frozenset(),
    *,
    eic_known: bool | None = None,
) -> tuple[Assumption, ...]:
    """Return the conventions and declared reported baselines used by this row.

    ``reported_lines`` holds the ids of the form's line-conditional
    assumptions whose line was 1; one marked ``eitc_undetermined_only`` is
    reported only while the inputs leave the federal earned income credit
    undetermined. On OTS it holds the graph form's line-conditional ids that
    the same test applied to the OTS result selected (ca_ots_reported_lines),
    reported with the graph's text. On the graph, each ``reported_when``
    entry whose condition holds is reported: ``inputs`` are the validated
    (normalized) inputs, ``present`` the input fields the caller supplied
    non-null and ``supplied`` the active state facts.
    """
    if row.engine == "graph" and (manifest := manifest_for(row.year)):
        fields = concept_fields(row.year)
        records = [
            Assumption(
                id=entry["id"],
                state=None,
                input_path=entry["input"] or None,
                value=entry["value"],
                text=entry["message"],
            )
            for entry in manifest["federal"]["reported_when"]
            if _report_condition_holds(entry["when"], fields, inputs or {}, present, {})
        ]
    else:
        records = []
    records += [
        convention.record()
        for convention in _CONVENTIONS
        if convention.state == row.state
        and row.status in convention.statuses
        and row.year in convention.years
        and row.engine in convention.engines
        and not any(
            (inputs or {}).get(name) is not None for name in convention.unless_supplied
        )
    ]
    long_term_gains = (inputs or {}).get("long_term_capital_gains")
    if (
        row.state == "WA"
        and row.year >= WA_CAPITAL_GAINS_EXCISE_FIRST_YEAR
        and isinstance(long_term_gains, (int, float))
        and long_term_gains > 0
    ):
        records.append(WA_CAPITAL_GAINS_EXCISE_ASSUMPTION)
    if (
        row.engine == "ots"
        and reported_lines
        and (form := jurisdiction_form(row.year, row.state))
    ):
        records.extend(
            Assumption(
                id=convention["id"],
                state=row.state,
                input_path=convention["input"] or None,
                value=None,
                text=convention["message"],
            )
            for convention in form.get("line_conventions", ())
            if convention["id"] in reported_lines
        )
    if row.engine == "graph" and (form := jurisdiction_form(row.year, row.state)):
        for convention in form.get("conventions", ()):
            if any(
                supplied.get(field) is not None
                for field in convention.get("unless_supplied", ())
            ):
                continue
            value = (inputs or {}).get(convention["input"])
            if getattr(value, "value", value) == convention["equals"]:
                records.append(
                    Assumption(
                        id=convention["id"],
                        state=row.state,
                        input_path=convention["input"],
                        value=convention["equals"],
                        text=convention["message"],
                    )
                )
        fields = concept_fields(row.year)
        records.extend(
            Assumption(
                id=entry["id"],
                state=row.state,
                input_path=entry["input"] or None,
                value=entry["value"],
                text=entry["message"],
            )
            for entry in form["reported_when"]
            if _report_condition_holds(
                entry["when"], fields, inputs or {}, present, supplied
            )
        )
        for convention in form.get("line_conventions", ()):
            if convention["id"] not in reported_lines or (
                convention["eitc_undetermined_only"]
                and (_eitc_determined(inputs or {}) if eic_known is None else eic_known)
            ):
                continue
            records.append(
                Assumption(
                    id=convention["id"],
                    state=row.state,
                    input_path=convention["input"] or None,
                    value=None,
                    text=convention["message"].replace(
                        "3.05% (2024) or 3% (2025)",
                        "3.05% (2024)" if row.year == 2024 else "3% (2025)",
                    )
                    if row.state == "IN"
                    else convention["message"],
                )
            )
        for fact in form["facts"]:
            if fact["kind"] != "state" or supplied.get(fact["field"]) is not None:
                continue
            for policy in fact["policies"]:
                if policy["status"] == row.status and policy["absence"] == "baseline":
                    path = f"state_facts.{row.state}.{fact['field']}"
                    records.append(
                        Assumption(
                            id=f"{path}:{policy['status']}",
                            state=row.state,
                            input_path=path,
                            value=policy["value"],
                            text=f"{fact['description']} Source: {policy['citation']}",
                        )
                    )
    return tuple(sorted(records, key=lambda record: record.id))


def fact_row(
    year: object, state: object, status: object, engine: Engine | None
) -> FactRow:
    """Normalize request values (enums or strings) into a FactRow."""
    state_value = getattr(state, "value", state)
    return FactRow(
        year=int(getattr(year, "value", year)),
        state=None if state_value in (None, "", OTSState.NONE.value) else state_value,
        status=OTSFilingStatus(getattr(status, "value", status)).value,
        engine=engine,
    )
