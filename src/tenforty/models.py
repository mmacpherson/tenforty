"""Configuration to map from taxpayer space to tax-return space.

This module contains a set of classes used for the configuration and setup of the
tenforty application. The classes are designed to be self-explanatory and are
used primarily for structuring and organizing configuration data.
"""

# ruff: noqa: D101
import json
import math
import warnings
from collections.abc import Callable, Iterable, Mapping
from decimal import ROUND_HALF_UP, Context, Decimal
from enum import Enum
from fractions import Fraction
from functools import partial
from typing import Any

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    FiniteFloat,
    PrivateAttr,
    TypeAdapter,
    ValidationError,
    ValidatorFunctionWrapHandler,
    computed_field,
    field_validator,
    model_validator,
)
from pydantic_core import PydanticKnownError

from . import _ots_form_models

try:
    from enum import StrEnum
except ImportError:

    class StrEnum(str, Enum):
        def __str__(self):  # noqa: D105
            return self.value


DECIMAL_CONTEXT = Context(prec=60, rounding=ROUND_HALF_UP)
"""A fixed context for whole-dollar rounding, so no result depends on the
caller's ambient decimal context (precision, rounding or traps)."""


class OTSErrorPolicy(StrEnum):
    RAISE = "raise"
    WARN = "warn"
    IGNORE = "ignore"


class OTSError(Exception):
    """Raised when OTS returns a non-zero exit code."""

    def __init__(  # noqa: D107
        self,
        exit_code: int,
        year: int,
        form: str,
        message: str | None = None,
    ):
        self.exit_code = exit_code
        self.year = year
        self.form = form
        super().__init__(
            message or f"OTS returned exit code {exit_code} for {year}/{form}"
        )


class OTSInputError(ValueError):
    """Raised before any native call when a raw OTS form value cannot be read.

    OTS parses its input file with helpers that call ``exit(1)`` on a value they
    cannot parse, which would end the Python process, so ``evaluate_form``
    checks each caller-supplied value against the field the template declares.
    """

    def __init__(self, year: int, form_id: str, key: str, problem: str):  # noqa: D107
        self.year = year
        self.form_id = form_id
        self.key = key
        super().__init__(f"{year}/{form_id} field {key!r}: {problem}")


class OTSParseError(Exception):
    """Raised when OTS output cannot be parsed."""

    def __init__(self, message: str, raw_output: str | None = None):  # noqa: D107
        self.raw_output = raw_output
        super().__init__(message)


class UnsupportedReturnError(ValueError):
    """Raised before evaluation when no requested backend can compute the return.

    It covers an unsupported year, state or input concept for the selected
    backend, and is raised whatever ``on_error`` says: it describes the request,
    not a failed computation.
    """

    def __init__(
        self,
        *args: object,
        code: str | None = None,
        identifier: str | None = None,
        details: dict[str, object] | None = None,
    ) -> None:
        """Carry stable identifiers for generated obligation refusals."""
        super().__init__(*args)
        self.code = code
        self.identifier = identifier
        self.details = details if details is not None else {}


class UnsupportedInputError(UnsupportedReturnError, NotImplementedError):
    """Raised when a backend does not compute a nonzero input it was given."""


class BackendUnavailableError(ImportError, RuntimeError):
    """Raised when the selected backend's compiled extension is not installed."""


def validate_on_error(on_error: str) -> OTSErrorPolicy:
    """Return the policy for ``on_error``, rejecting anything not a policy."""
    try:
        return OTSErrorPolicy(on_error)
    except ValueError:
        choices = ", ".join(repr(policy.value) for policy in OTSErrorPolicy)
        raise ValueError(
            f"Unknown on_error policy: {on_error!r}; expected one of {choices}"
        ) from None


class OutputFieldSpec(BaseModel):
    """Specification for validating an OTS output field."""

    name: str
    ots_key: str
    required: bool = True
    min_value: float | None = None
    max_value: float | None = None


_BASE_1040_OUTPUT_FIELDS = [
    OutputFieldSpec(name="taxable_income", ots_key="L15", required=True, min_value=0),
    OutputFieldSpec(name="total_tax", ots_key="L24", required=True, min_value=0),
    OutputFieldSpec(
        name="tax_bracket",
        ots_key="tax_bracket",
        required=False,
        min_value=0,
        max_value=37,
    ),
    OutputFieldSpec(
        name="effective_tax_rate",
        ots_key="effective_tax_rate",
        required=False,
        min_value=0,
        max_value=100,
    ),
]


def federal_1040_output_fields(year: int) -> list[OutputFieldSpec]:
    """Return 1040 output field specs with the correct AGI key for the given year."""
    agi_key = "L11b" if year >= 2025 else "L11"
    return [
        OutputFieldSpec(name="agi", ots_key=agi_key, required=True, min_value=0),
        *_BASE_1040_OUTPUT_FIELDS,
    ]


class OTSYear(Enum):
    YEAR_2018 = 2018
    YEAR_2019 = 2019
    YEAR_2020 = 2020
    YEAR_2021 = 2021
    YEAR_2022 = 2022
    YEAR_2023 = 2023
    YEAR_2024 = 2024
    YEAR_2025 = 2025


class FederalYear(Enum):
    """Graph-only federal years without an OTS return."""

    YEAR_2026 = 2026


class OTSFilingStatus(StrEnum):
    SINGLE = "Single"
    MARRIED_JOINT = "Married/Joint"
    HEAD_OF_HOUSEHOLD = "Head_of_House"
    MARRIED_SEPARATE = "Married/Sep"
    WIDOW_WIDOWER = "Widow(er)"


class OTSDeductionType(StrEnum):
    AUTO = "Auto"
    STANDARD = "Standard"
    ITEMIZED = "Itemized"


# Graph encoding of the election on us_1040_DeductionChoice: negative forces
# the standard deduction, positive forces Schedule A, zero takes the larger.
DEDUCTION_CHOICE_ENCODING = {"Auto": 0.0, "Standard": -1.0, "Itemized": 1.0}

# Public inputs that reach the OTS federal return through a computed field,
# so they can be emptied when the standard deduction is forced.
OTS_INPUT_CARRIERS = {
    "itemized_deductions": "schedule_a_other_deductions",
    "state_and_local_taxes": "schedule_a_state_and_local_taxes",
    "federal_itemized": "schedule_a_other_itemized",
}

# OTS input keys that a year's program accepts but never uses, so a natural
# mapped to one is dropped. The 2018 and 2019 US_1040 programs keep an AMTwsN
# line only when 3 <= N < 3, which no N satisfies, and their `amtws[3]`
# assignment is commented out; 2020 onward read AMTws3 with GetLine. AMTws3 is
# where incentive_stock_option_gains is mapped (Form 6251 line 2i).
OTS_UNREAD_INPUT_KEYS: dict[tuple[int, str], frozenset[str]] = {
    (2018, "US_1040"): frozenset({"AMTws3"}),
    (2019, "US_1040"): frozenset({"AMTws3"}),
}


class FederalItemized(BaseModel):
    """Federal itemized deductions other than taxes, as already-allowable amounts.

    Both amounts are prepared by the caller, net of every federal floor, cap
    and limitation (the 7.5%-of-AGI medical floor, charitable limits and so
    on), and both **exclude** every tax that ``state_and_local_taxes`` carries
    (Schedule A line 5d): those are taken, capped and added back for the AMT
    from that input alone, and must not be counted twice.

    - ``regular_tax``: the amount allowed for the regular tax.
    - ``amt``: the same deductions as allowed for the alternative minimum tax,
      the amount that stays deducted in alternative minimum taxable income.
      Where Form 6251 refigures one of them (investment interest on line 2c,
      for example), ``amt`` is the refigured amount; it may exceed
      ``regular_tax``. ``regular_tax - amt`` enters AMTI only when the return
      itemizes.

    Neither has a default: there is no assumed AMT treatment. This is the
    federal amount only; it is not a state's itemized deduction, which a state
    defines by its own rules. The amounts are held fixed in derivatives and in
    the solver; a floor inside them (the medical floor) does not move with
    income.
    """

    model_config = ConfigDict(frozen=True, extra="forbid", strict=True)

    regular_tax: FiniteFloat = Field(ge=0.0)
    amt: FiniteFloat = Field(ge=0.0)

    @model_validator(mode="before")
    @classmethod
    def accept_integers(cls, data: object) -> object:
        """Take whole-number amounts as floats; strict mode refuses bool and str."""
        if isinstance(data, dict):
            return {
                key: float(value)
                if isinstance(value, int) and not isinstance(value, bool)
                else value
                for key, value in data.items()
            }
        return data


class LegacyItemizedDeductionsWarning(DeprecationWarning):
    """``itemized_deductions`` is deprecated in favour of ``federal_itemized``."""


class OTSBackendDeprecationWarning(FutureWarning):
    """Explicit ``backend="ots"`` is deprecated for 2024 and later tax years."""


LEGACY_ITEMIZED_MESSAGE = (
    "itemized_deductions is deprecated and will be removed in the first release "
    "after the NC, MD and ME itemized slices and the OTS AZ/CA/NY follow-ups "
    "(tenforty-nuc6). It does not say how much of the amount the AMT allows, so "
    "its AMT treatment is a backend convention, reported in result.assumptions. "
    "Pass federal_itemized=tenforty.FederalItemized(regular_tax=..., amt=...) "
    "instead; you must determine the amount the AMT allows yourself. "
    "See docs/itemized-deductions.md."
)


class OTSState(Enum):
    NONE = None

    AL = "AL"
    AR = "AR"
    AZ = "AZ"
    CA = "CA"
    CO = "CO"
    CT = "CT"
    DC = "DC"
    DE = "DE"
    GA = "GA"
    HI = "HI"
    IA = "IA"
    ID = "ID"
    IL = "IL"
    IN = "IN"
    KS = "KS"
    KY = "KY"
    LA = "LA"
    MA = "MA"
    MD = "MD"
    ME = "ME"
    MI = "MI"
    MS = "MS"
    MN = "MN"
    MO = "MO"
    MT = "MT"
    NC = "NC"
    ND = "ND"
    NE = "NE"
    NH = "NH"
    NJ = "NJ"
    NM = "NM"
    NY = "NY"
    OH = "OH"
    OK = "OK"
    OR = "OR"
    PA = "PA"
    RI = "RI"
    SC = "SC"
    UT = "UT"
    VA = "VA"
    VT = "VT"
    WV = "WV"
    WI = "WI"

    # No income-tax states are easy to support! :)
    AK = "AK"
    FL = "FL"
    NV = "NV"
    SD = "SD"
    TN = "TN"
    TX = "TX"
    WA = "WA"
    WY = "WY"


STATE_TO_FORM = {
    OTSState.NONE: None,
    #
    OTSState.AL: "AL_40",
    OTSState.AR: "AR_AR1000F",
    OTSState.AZ: "AZ_140",
    OTSState.CA: "CA_540",
    OTSState.CO: "CO_Form104",
    OTSState.CT: "CT_1",
    OTSState.DC: "DC_D40",
    OTSState.DE: "DE_PIT_RES",
    OTSState.GA: "GA_500",
    OTSState.HI: "HI_N11",
    OTSState.IA: "IA_IA1040",
    OTSState.ID: "ID_FORM40",
    OTSState.IL: "IL_1040",
    OTSState.IN: "IN_IT40",
    OTSState.KS: "KS_K40",
    OTSState.KY: "KY_740",
    OTSState.LA: "LA_IT540",
    OTSState.MA: "MA_1",
    OTSState.MD: "MD_502",
    OTSState.ME: "ME_1040ME",
    OTSState.MI: "MI_1040",
    OTSState.MS: "MS_80105",
    OTSState.MN: "MN_M1",
    OTSState.MO: "MO_1040",
    OTSState.MT: "MT_Form2",
    OTSState.NC: "NC_D400",
    OTSState.ND: "ND_1",
    OTSState.NE: "NE_1040N",
    OTSState.NH: "NH_DP10",
    OTSState.NJ: "NJ_1040",
    OTSState.NM: "NM_PIT1",
    OTSState.NY: "NY_IT201",
    OTSState.OH: "OH_IT1040",
    OTSState.OK: "OK_511",
    OTSState.OR: "OR_40",
    OTSState.PA: "PA_40",
    OTSState.RI: "RI_1040",
    OTSState.SC: "SC_1040",
    OTSState.UT: "UT_TC40",
    OTSState.VA: "VA_760",
    OTSState.VT: "VT_IN111",
    OTSState.WV: "WV_IT140",
    OTSState.WI: "WI_Form1",
    # No income-tax states
    OTSState.AK: None,
    OTSState.FL: None,
    OTSState.NV: None,
    OTSState.SD: None,
    OTSState.TN: None,
    OTSState.TX: None,
    OTSState.WA: None,
    OTSState.WY: None,
}


class OTSFieldTerminator(Enum):
    SEMICOLON = "semicolon"
    NEWLINE = "newline"


class OTSFieldKind(Enum):
    """The kind of value the OTS program parses for a template line."""

    NUMBER = "number"
    INTEGER = "integer"
    BOOLEAN = "boolean"
    TEXT = "text"
    WORD = "word"


class OTSField(BaseModel):
    """Typically, represents one line of input in a tax form."""

    key: str
    default: int | float | str | None = None
    terminator: OTSFieldTerminator = OTSFieldTerminator.SEMICOLON
    kind: OTSFieldKind | None = None


class OTSForm(BaseModel):
    form_id: str
    year: int
    fields: list[OTSField]


class NaturalFormMapping(BaseModel):
    form_id: str
    year: int
    input_map: dict[str, Callable | str]
    output_map: dict[str, str]
    fed_import_map: dict[str, str] = {}
    # Applied to a natural output after `output_map` names it, for a quantity the
    # form defines from an OTS line rather than reporting the line itself.
    output_transforms: dict[str, Callable[[float], float]] = {}
    # Like `output_transforms`, but computed from the form's raw OTS output lines
    # for a quantity that no single line reports.
    output_line_transforms: dict[str, Callable[[dict[str, Any]], float]] = {}


class SubordinateFormConfig(BaseModel):
    year: int
    form_id: str
    phase: int
    input_map: dict[str, Callable | str]
    export_map: dict[str, str] = {}
    fed_import_map: dict[str, str] = {}
    output_map: dict[str, str] = {}
    total_tax_key: str | None = None
    defaults: dict[str, str] = {}
    # Naturals this form consumes through `fed_import_map` rather than directly.
    # Activation is decided on the inputs a form consumes, and a value arriving
    # from the federal return is invisible to `input_map` — so without this a
    # filer whose only investment income is capital gains would never trigger
    # Form 8960 at all.
    activation_naturals: list[str] = []


def _ots_form(entry: dict[str, Any]) -> OTSForm:
    return OTSForm(
        year=entry["year"],
        form_id=entry["form_id"],
        fields=[
            OTSField(key=key, default=default, terminator=terminator, kind=kind)
            for key, default, terminator, kind in entry["fields"]
        ],
    )


OTS_FORM_CONFIG = dict(
    ((form.year, form.form_id), form)
    for form in map(_ots_form, _ots_form_models.OTS_FORM_CONFIG)
)


SCHEDULE_1A_FIRST_YEAR = 2025
SCHEDULE_1A_INPUTS = ("qualified_tips", "qualified_overtime", "vehicle_loan_interest")
RETIREMENT_DISTRIBUTION_PAIRS = (
    ("ira_distributions", "taxable_ira_distributions"),
    ("pensions", "taxable_pensions"),
)
RETIREMENT_INCOME_INPUTS = (
    "social_security_benefits",
    "ira_distributions",
    "taxable_ira_distributions",
    "pensions",
    "taxable_pensions",
    "unemployment_compensation",
)
"""The public retirement and unemployment income amounts (Form 1040 lines
4a-6a, Schedule 1 line 7), computed on the graph backend only."""
_SPOUSE_BOX_STATUSES = frozenset(
    {OTSFilingStatus.MARRIED_JOINT, OTSFilingStatus.MARRIED_SEPARATE}
)
SE_OWNER_PROFIT_INPUTS = (
    "filer_self_employment_income",
    "spouse_self_employment_income",
)
SE_OWNER_WAGE_INPUTS = ("filer_social_security_wages", "spouse_social_security_wages")
SE_OWNER_INPUTS = SE_OWNER_PROFIT_INPUTS + SE_OWNER_WAGE_INPUTS
"""The per-spouse Schedule SE inputs: a Married/Joint return's self-employment
income split by owner, and each owner's covered wages."""


def refuse_aggregate_with_owner_split(values: Mapping[str, object]) -> None:
    """Refuse self_employment_income passed with the per-spouse pair.

    The pair replaces the household aggregate, so both together would count the
    same income twice or contradict it. A zero aggregate adds nothing and passes.
    """
    owners = [name for name in SE_OWNER_PROFIT_INPUTS if values.get(name) is not None]
    aggregate = values.get("self_employment_income") or 0.0
    if owners and aggregate:
        raise ValueError(
            "Pass self_employment_income or the per-spouse pair "
            "filer_self_employment_income and spouse_self_employment_income, not "
            f"both (self_employment_income={aggregate!r}): the pair replaces the "
            "household total, which tenforty computes as their sum."
        )


def separate_parent_route(
    num_eitc_children: int | None,
    apart_last_six_months: bool | None,
    separation_agreement_or_decree: bool | None,
    separate_homes_at_year_end: bool | None,
) -> str:
    """26 USC 32(d)(2)(B). A decisive answer on either route settles the test."""
    if num_eitc_children == 0:
        return "no_child"
    if apart_last_six_months:
        return "apart"
    if separation_agreement_or_decree and separate_homes_at_year_end:
        return "document"
    if apart_last_six_months is None:
        return "apart_last_six_months"
    if separation_agreement_or_decree is False or separate_homes_at_year_end is False:
        return "barred"
    if separation_agreement_or_decree is None:
        return "separation_agreement_or_decree"
    return "separate_homes_at_year_end"


class TaxReturnInput(BaseModel):
    model_config = ConfigDict(allow_inf_nan=False)

    _ordinary_before_lift: float | None = PrivateAttr(default=None)
    _ordinary_raised: bool = PrivateAttr(default=False)
    _state_facts: dict[str, object] = PrivateAttr(default_factory=dict)
    """The state facts active for this return (tenforty.state_facts), set by the
    public API after validation; read by the graph backend's fact lowerings."""

    year: OTSYear | FederalYear = Field(
        default=OTSYear.YEAR_2025,
        description="Tax year 2018 through 2026. Every 2026 estimate is provisional pending final IRS guidance.",
    )
    state: OTSState = OTSState.NONE
    filing_status: OTSFilingStatus = OTSFilingStatus.SINGLE
    num_dependents: int = Field(
        default=0,
        ge=0,
        description=(
            "Total number of dependents claimed on the return (the Form 1040 "
            "Dependents section): qualifying children and qualifying relatives "
            "alike; a count, so at least 0 (a negative count raises "
            "ValidationError). Each is either a child tax credit qualifying child (see "
            "num_ctc_dependents) or gets the $500 credit for other dependents "
            "(Schedule 8812 lines 6-7). Both credits share the phase-out and the "
            "tax-liability limit, and together are federal_child_tax_credit (Form "
            "1040 line 19). Applied for 2023-2025 on the OTS backend and 2024-2026 "
            "on the graph backend; for 2018-2022 OTS reads the count but applies "
            "neither credit. Not modeled: the refundable additional child tax "
            "credit (a payment, not part of total tax) and the dependent care "
            "credit. The earned income credit is reported separately "
            "(federal_earned_income_credit; see num_eitc_children and "
            "eitc_eligible). Some state returns also read this "
            "count as their dependent count (graph: AZ, CA, IL, IN, MS, NJ, NY, OH, OR, VA and WI; OTS: the state "
            "forms that map it); graph returns for other states take dependents "
            "through dependent_exemptions. The OR graph uses it for its regular "
            "exemption credit and derives the taxpayer/spouse base from filing "
            "status; dependent_exemptions is not mapped for OR, and additional "
            "Oregon exemptions, including severe-disability exemptions, are "
            "unsupported. The NY graph takes $1,000 per dependent on IT-201 line "
            "36 and counts the same total in its household credit. The OH graph uses the total for MAGI-tiered "
            "personal/dependent exemptions and the exemption credit, adding the "
            "filing-status taxpayer/spouse base; dependent_exemptions is not "
            "mapped for OH. OH claimable-filer and business-income adjustments "
            "are unsupported. The MS graph adds $1,500 per total dependent to "
            "the additional exemption amount, with the form's half-share rule "
            "for MFS. The IN graph adds $1,000 per total dependent and requires "
            "the two IN additional-exemption child counts. It does not include IN "
            "blind or adopted-child exemptions: a filer with either passes the full "
            "Schedule 3 line 7 total as dependent_exemptions instead of "
            "num_dependents. A NY graph married-filing-separately return takes "
            "the spouse's dependents for its household credit as "
            "state_facts.NY(spouse_dependents=...). The NY claimable-filer and "
            "A6 household-credit controls are raw graph inputs only."
        ),
    )
    num_ctc_dependents: int | None = Field(
        default=None,
        ge=0,
        description=(
            "How many of num_dependents are qualifying children for the federal "
            "child tax credit: under 17 at the end of the year, each with a valid "
            "SSN, and meeting the qualifying-child tests (Schedule 8812 line 4; "
            "$2,000 each for 2024, $2,200 for 2025 and 2026). Unset means every dependent "
            "is one. Set it lower when some dependents only get the $500 credit "
            "for other dependents: children 17 or older (including students), "
            "dependents without an SSN valid for employment (e.g. with an ITIN or "
            "ATIN), and qualifying relatives such as a parent. For example, two "
            "children aged 10 and 18 are num_dependents=2, num_ctc_dependents=1. "
            "The NC graph uses this same qualifying-child count for D-400 line "
            "10a and its income-tiered line 10b child deduction; other dependents "
            "do not qualify. The default to num_dependents applies there too. "
            "The AZ graph enters this count in Form 140 box 10a ($100 each) and "
            "the other dependents in box 10b ($25), so a child under 17 without "
            "an SSN is credited $25 there rather than $100. "
            "Must not exceed num_dependents (ValueError). For 2025, OBBBA also "
            "requires an SSN for the filer (at least one spouse on a joint "
            "return) to claim the child tax credit; that is not checked."
        ),
    )
    num_eitc_children: int | None = Field(
        default=None,
        ge=0,
        description=(
            "Qualifying children for the federal earned income credit (Schedule "
            "EIC; the credit counts at most 3): each meets the relationship test, "
            "is under 19 at the end of the year, or under 24 and a full-time "
            "student, or any age and permanently and totally disabled, has an SSN "
            "valid for employment, lived with the filer in the U.S. for more than "
            "half the year, and is not used by another person to claim the EIC "
            "(Pub 596 Rules 8 and 9). This is not the dependent or child tax "
            "credit count and is never inferred from them: a noncustodial parent "
            "claiming a child's child tax credit under Form 8332 cannot claim "
            "that child for the EIC, and a child aged 17-18, or a student under "
            "24, can qualify for the EIC but not the child tax credit. With "
            "eitc_eligible=True it determines federal_earned_income_credit; "
            "unset, the credit is not determined (None) unless eitc_eligible is "
            "False. Graph backend only."
        ),
    )
    apart_last_six_months: bool | None = Field(
        default=None,
        description="For Married/Sep EIC, did you and your spouse have different main homes "
        "throughout July 1 to December 31? num_eitc_children already requires residence "
        "with you for more than half the year. This is separate from lived_with_spouse.",
    )
    separation_agreement_or_decree: bool | None = Field(
        default=None,
        description="If you shared a main home in the last six months, did you have a written "
        "separation agreement, separate maintenance decree or related instrument, or a decree "
        "requiring support or maintenance payments? Exclude divorce. Sections 32(d)(2) and "
        "121(d)(3)(C) name these documents. IRS Publication 596 describes legal separation "
        "under state law more narrowly.",
    )
    separate_homes_at_year_end: bool | None = Field(
        default=None,
        description="If relying on the agreement or decree, were you and your spouse members "
        "of different households on December 31?",
    )
    eitc_eligible: bool | None = Field(
        default=None,
        description=(
            "Whether the filer meets the federal earned income credit conditions "
            "the other inputs do not establish (Pub 596): a valid SSN for the "
            "filer (both spouses on a joint return) (Rule 2), U.S. citizen or "
            "resident alien all year (Rule 4), no Form 2555 (Rule 5), not "
            "another taxpayer's qualifying child (Rule 10), and not barred from "
            "the credit after a disallowance; and, with no qualifying child, the "
            "whole of Rule 11 (one person, the filer or on a joint return either "
            "spouse, is at least 25 and under 65 at the end of the year, by Rule "
            "11's own birth-date bounds and death rule), nobody's dependent "
            "(Rule 12) or qualifying child (Rule 13), and a main home in the U.S. "
            "for more than half the year (Rule 14). filer_65_or_older and "
            "spouse_65_or_older never affect the credit: they follow the "
            "standard deduction's birthday convention and cannot express Rule "
            "11. It never overrides what is computed: the earned income, AGI and "
            "investment income limits (Rules 1, 6, 7 and 15) and the filing "
            "status. False means "
            "the credit is 0. True with num_eitc_children computes it. Unset "
            "(or True without num_eitc_children), federal_earned_income_credit "
            "is None: not determined. Missouri graph returns, whose line 9 "
            "subtracts the credit, need the facts and raise "
            "UnsupportedInputError without them, as do derivatives whose output "
            "reads the credit and solves whose answer depends on it. Married/Sep requires a qualifying child and "
            "either apart_last_six_months or both separation_agreement_or_decree "
            "and separate_homes_at_year_end. Graph backend only."
        ),
    )
    standard_or_itemized: OTSDeductionType = Field(
        default=OTSDeductionType.AUTO,
        description=(
            "The federal Form 1040 deduction election. 'Auto' (the default) takes "
            "the larger of the standard deduction and Schedule A. 'Standard' "
            "forces the standard deduction even when Schedule A is larger; "
            "'Itemized' forces Schedule A even when it is smaller or zero (IRC "
            "63(e); Schedule A line 18). A married-filing-separately filer whose "
            "spouse itemizes on the federal return may not take the standard "
            "deduction (IRC 63(c)(6)(A)): pass 'Itemized', because 'Auto' does "
            "not know the spouse's choice and takes the larger. Before 'Auto' existed, 'Standard' meant "
            "the larger of the two. The election sets Form 6251 line 2a. It does "
            "not choose a state's deduction method: states apply their own rules "
            "to the same inputs, or import the federal result. On the OTS "
            "backend, 'Standard' with a nonzero Schedule A input raises "
            "UnsupportedInputError for AZ, CA and NY, whose OTS programs build "
            "their own itemized deduction from the federal Schedule A."
        ),
    )
    w2_income: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Wages, salaries and tips (federal W-2 box 1), at least 0: box 1 "
            "cannot be negative, so a negative amount raises ValidationError "
            "(0 and -0.0 are accepted). Pennsylvania returns "
            "take it as PA-40 line 1a compensation and report "
            "pa.pa_40.line_1a.federal_wages, since PA also taxes elective "
            "deferrals box 1 leaves out; the PA graph takes W-2 box 16 instead "
            "when state_facts.PA.state_wages is given. New Jersey returns take "
            "it as NJ-1040 line 15 and report nj.nj_1040.line_15.federal_wages, "
            "since line 15 is W-2 box 16, which also holds retirement "
            "contributions New Jersey taxes; the NJ graph takes box 16 as "
            "state_facts.NJ.state_wages. California returns report "
            "ca.schedule_ca.line_1.federal_wages, since California taxes health "
            "savings account contributions box 1 leaves out; the CA graph adds "
            "box 16 less box 1 on Schedule CA (540) line 1 when "
            "state_facts.CA.state_wages is given."
        ),
    )
    taxable_interest: float = 0.0
    tax_exempt_interest: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Tax-exempt interest (Form 1040 line 2a). Not taxed and not in AGI; "
            "it counts as investment income for the earned income credit's "
            "limit (Pub 596 Worksheet 1), on the graph backend. The PA graph "
            "reads it with state_facts.PA.taxable_exempt_interest, required "
            "when this is nonzero: that part (other states' obligations) is "
            "PA-taxable, interest on PA-40 line 2 and exempt-interest "
            "dividends on line 3; the graph adds the whole part to line 2. The "
            "NJ graph reads it with state_facts.NJ.taxable_exempt_interest, "
            "also required when this is nonzero: that part is NJ-taxable "
            "interest on NJ-1040 line 16a, and the rest is line 16b. The NY "
            "graph reads it with state_facts.NY.taxable_exempt_interest, also "
            "required when this is nonzero, and adds that part on IT-201 line "
            "20. The MA graph reads it with "
            "state_facts.MA.taxable_exempt_interest, also required when this "
            "is nonzero: that part is Massachusetts 5.0% interest income on "
            "Schedule B. The AZ graph reads it with "
            "state_facts.AZ.taxable_exempt_interest, also required when this "
            "is nonzero: that part (other states' municipal bonds) is added on "
            "Form 140 line 15. The CA graph reads it with "
            "state_facts.CA.taxable_exempt_interest, also required when this "
            "is nonzero, and adds that part on Schedule CA (540) line 2, column "
            "C. The OH graph reads it with state_facts.OH.taxable_exempt_interest, "
            "also required when this is nonzero, and adds that part (other "
            "states' obligations) on the Schedule of Adjustments line 1. The IL "
            "graph adds all of it on IL-1040 line 2, Illinois bonds included, and "
            "requires state_facts.IL.taxable_exempt_interest when this is "
            "nonzero: the rest (Schedule M lines 34-35, listed exempt "
            "obligations) is subtracted. The ME "
            "graph reads it with state_facts.ME.taxable_exempt_interest, also "
            "required when this is nonzero, and adds that part (other states' "
            "and their municipalities' bonds) on Form 1040ME Schedule 1A line "
            "1. The IN "
            "graph reads it with state_facts.IN.taxable_exempt_interest, also "
            "required when this is nonzero: that part (other states' obligations "
            "acquired after 2011) is added back on Schedule 1 line 3. The MS "
            "graph reads it with state_facts.MS.taxable_exempt_interest, also "
            "required when this is nonzero, and adds that part (other states' "
            "obligations) to Form 80-105 line 43. No other "
            "state return adds it to state income; such a return with a "
            "nonzero amount reports that in assumptions."
        ),
    )
    qualified_dividends: float = 0.0
    ordinary_dividends: float = 0.0
    short_term_capital_gains: float = Field(
        default=0.0,
        description=(
            "Net short-term capital gain or loss after any carryover (federal Schedule D), taken "
            "unchanged as the state amount. OTS NJ enters it with "
            "long_term_capital_gains on NJ-1040 line 19: no NJ basis, "
            "taxability or business-property difference on Schedule NJ-DOP is "
            "modeled; graph NJ does the same, and a NJ return with a nonzero "
            "gain or loss reports nj.nj_1040.line_19.federal_gains, since New "
            "Jersey allows no capital loss carryover. OTS PA enters it with "
            "long_term_capital_gains on PA-40 "
            "line 5, taking the household federal amount as the PA amount: PA "
            "basis differences are not modeled, and on a joint return PA's rule "
            "that one spouse's loss cannot offset the other's gain is not "
            "applied; such a return reports the assumption "
            "pa.pa_40.joint_class_household_totals. The PA graph does the same, "
            "rounding the line 5 sum to whole dollars. A PA return with a "
            "nonzero gain or loss reports pa.pa_40.line_5.federal_gains."
        ),
    )
    long_term_capital_gains: float = Field(
        default=0.0,
        description=(
            "Net long-term capital gain or loss after any carryover (federal Schedule D). OTS NJ "
            "nets it with short_term_capital_gains on NJ-1040 line 19, and OTS "
            "PA on PA-40 line 5 (see "
            "short_term_capital_gains)."
        ),
    )
    collectibles_gain: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "The part of long_term_capital_gains that is collectibles gain (28% "
            "rate gain: art, antiques, coins, stamps, gems, bullion and other "
            "collectibles held more than one year, reported on Form 8949 Part "
            "II). It is not added to long_term_capital_gains: pass the whole "
            "long-term gain there as well. A positive amount enters Schedule D "
            "line 18 and the tax is figured on the Schedule D Tax Worksheet, "
            "which taxes this gain at the ordinary rates up to the top of the "
            "24% bracket and at 28% above it; for the AMT it stays in Form 6251 "
            "line 17 at 26%/28%. collectibles_gain plus "
            "unrecaptured_section_1250_gain may not exceed "
            "long_term_capital_gains. With a positive amount, a negative "
            "short_term_capital_gains raises UnsupportedInputError: the 28% "
            "Rate Gain Worksheet's netting of losses is not modeled. Other "
            "sources of 28% rate gain (the section 1202 exclusion, 1099-DIV "
            "box 2d, Schedule K-1, Form 2439) are not inputs. Computed by the "
            "federal graph for 2024-2026 only: OTS refuses a positive amount in "
            "every year (its Schedule D Tax Worksheet is wrong for it, or in "
            "2020-2021 has not been enabled). States do not "
            "apply their own treatment of collectibles; states that start from "
            "federal tax follow it. See result.assumptions."
        ),
    )
    unrecaptured_section_1250_gain: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "The part of long_term_capital_gains that is unrecaptured section "
            "1250 gain (the Unrecaptured Section 1250 Gain Worksheet line 12: "
            "depreciation taken on real property held more than one year and "
            "sold at a gain with no Form 4797 Part I entry, such as a former "
            "rental converted to personal use). It is not added to "
            "long_term_capital_gains: pass the whole long-term gain there as "
            "well. A positive amount enters Schedule D line 19 and the tax is "
            "figured on the Schedule D Tax Worksheet, which taxes this gain at "
            "the ordinary rates up to the top of the 24% bracket and at 25% "
            "above it, and at 25% on Form 6251 lines 35-37 for the AMT. The "
            "limits and refusals of collectibles_gain apply. Computed by the "
            "federal graph for 2024-2026 only: OTS refuses a positive amount in "
            "every year (it never computes the AMT's 25% tier, and before 2020 "
            "has no line for it)."
        ),
    )
    self_employment_income: float = Field(
        default=0.0,
        description=(
            "Net profit or loss from a sole proprietorship (federal Schedule C "
            "line 31), which also drives Schedule SE, taken unchanged as the "
            "state amount. OTS NJ enters it on NJ-1040 line 18: the NJ-BUS-1 "
            "Part I adjustments to the federal figure and the NJ-BUS-2 "
            "alternative business calculation (including loss carryforwards) "
            "are not modeled; graph NJ does the same, and neither backend lets a "
            "net loss offset other NJ income. OTS PA enters it on PA-40 line 4: PA Schedule C "
            "adjustments are not modeled, and on a joint return one spouse's "
            "business loss is netted against the other's profit, which PA does "
            "not allow (reported as pa.pa_40.joint_class_household_totals). "
            "The PA graph enters it the same way. On a Married/Joint return this "
            "household total is figured as one Schedule SE; pass "
            "filer_self_employment_income and spouse_self_employment_income "
            "instead to figure one Schedule SE for each spouse (2024-2026, graph "
            "backend), with which the PA graph also figures line 4 per spouse. "
            "A nonzero value cannot be combined with that pair."
        ),
    )
    qbi_w2_wages: float = Field(
        default=0.0,
        ge=0.0,
        description="W-2 wages paid by the business for the qualified business income deduction.",
    )
    qbi_ubia: float = Field(
        default=0.0,
        ge=0.0,
        description="Unadjusted basis immediately after acquisition of qualified business property.",
    )
    qbi_is_sstb: bool | None = Field(
        default=None,
        description="Is this a specified service trade or business? Give an explicit answer when positive business income above the threshold requires it.",
    )
    rental_income: float = Field(
        default=0.0,
        description=(
            "Net rental, royalty, patent and copyright income or loss. Enter only losses allowed this year after passive loss limits (Form 8582). OTS PA "
            "enters it on PA-40 line 6: a line 6 loss is reported and offsets "
            "no other income, and on a joint return the household total is "
            "taken, so one spouse's loss is netted against the other's income, "
            "which PA does not allow (reported as "
            "pa.pa_40.joint_class_household_totals). The PA graph enters it the "
            "same way."
        ),
    )
    schedule_1_income: float = Field(
        default=0.0,
        description=(
            "Other income (federal Schedule 1 line 8z). No input applies the qualified business income deduction to S corporation or partnership income on Schedule K-1. The PA graph requires "
            "state_facts.PA.taxable_other_income, the PA-taxable part, when "
            "this is nonzero: PA classifies such income by source "
            "(compensation, gambling and lottery winnings, or not taxable), "
            "which the aggregate does not identify. The NJ graph requires "
            "state_facts.NJ.taxable_other_income, the part New Jersey taxes, "
            "when this is nonzero, added to NJ-1040 line 26 (unemployment "
            "compensation is not NJ income). The AZ graph requires "
            "state_facts.AZ.taxable_other_income, the part Arizona taxes, when "
            "this is nonzero; the rest (such as taxable Social Security, Form "
            "140 line 30) is subtracted. The CA graph requires "
            "state_facts.CA.taxable_other_income, the part California taxes, "
            "when this is nonzero, and subtracts the rest on Schedule CA (540) "
            "(state tax refunds, unemployment, California lottery winnings and "
            "Social Security are not California income). The OH graph requires "
            "state_facts.OH.taxable_other_income, the part in Ohio AGI, when "
            "this is nonzero, and deducts the rest on IT 1040 line 2b (state "
            "and local tax refunds, Social Security and railroad benefits). The "
            "IL graph requires state_facts.IL.taxable_other_income, the part "
            "Illinois taxes, when this is nonzero, and subtracts the rest on "
            "IL-1040 lines 5 to 7 (Social Security and qualified retirement "
            "income, state income tax refunds). The "
            "ME graph requires state_facts.ME.taxable_other_income, the part "
            "Maine taxes, when this is nonzero, and subtracts the rest on Form "
            "1040ME Schedule 1S (state income tax refunds, Social Security and "
            "railroad retirement benefits). The "
            "IN graph requires state_facts.IN.taxable_other_income, the part "
            "Indiana taxes, when this is nonzero, and deducts the rest on "
            "Schedule 2 (state tax refunds, Social Security and railroad "
            "retirement benefits, and the nontaxable part of unemployment "
            "compensation). The MS graph requires "
            "state_facts.MS.taxable_other_income, the whole-dollar part Form "
            "80-105 lines 45 to 48 tax, when this is nonzero; Mississippi "
            "exempts Social Security and retirement income (pensions, IRA and "
            "401(k) distributions) in total."
        ),
    )
    itemized_deductions: float = Field(
        default=0.0,
        description=(
            "Deprecated; use federal_itemized. An aggregate of itemized deductions "
            "other than state_and_local_taxes, whose AMT treatment it does not "
            "state: OTS enters it as Schedule A 'other taxes' (added back for the "
            "AMT), graph as 'other itemized deductions' (allowed for the AMT). "
            "Kept, with each backend's shipped numbers, as an approved "
            "compatibility exception reported in assumptions; it cannot be "
            "combined with federal_itemized."
        ),
    )
    federal_itemized: FederalItemized | None = Field(
        default=None,
        description=(
            "Federal itemized deductions other than taxes, as the amounts allowed "
            "for the regular tax and for the AMT (FederalItemized). None: not "
            "supplied."
        ),
    )
    state_and_local_taxes: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "State and local income (or general sales), real estate and personal "
            "property taxes paid: the Schedule A line 5d total, entered on line 5a "
            "(the backends treat lines 5a-5c alike, so the split does not matter). "
            "The federal return limits it on line 5e: for 2018-2024 to $10,000 ($5,000 "
            "married filing separately). For 2025 the State and Local Tax Deduction "
            "Worksheet starts from $40,000 for every status, reduces it by 30% of "
            "modified AGI over $500,000 ($250,000 MFS), floors it at $10,000, and "
            "only then halves the result for MFS: equivalently $20,000 less 15% of "
            "modified AGI over $250,000, not below $5,000. "
            "Modified AGI is taken to be AGI (no Puerto Rico, Form 2555 or Form 4563 "
            "exclusions). It only lowers taxable income when Schedule A is used, "
            "chosen automatically or by standard_or_itemized='Itemized', and the "
            "capped amount is added back for the AMT. itemized_deductions stays "
            "outside the cap. State returns do not read it."
        ),
    )
    qualified_tips: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Qualified tips already included in w2_income (W-2 box 7), for the 2025 and 2026 "
            "Schedule 1-A Part II deduction: up to $25,000, reduced by $100 per whole "
            "$1,000 of modified AGI over $150,000 ($300,000 married filing jointly); "
            "married filing separately cannot claim it. The deduction enters Form "
            "1040 line 13b, below AGI, with the standard or itemized deduction. "
            "Eligibility (a listed tipped occupation, valid SSN, not an SSTB) is the "
            "caller's fact. Self-employed tips are not modeled. 2025 and 2026. A nonzero "
            "value for an earlier year raises ValueError."
        ),
    )
    qualified_overtime: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Qualified overtime compensation already included in w2_income: the FLSA "
            "section 7 premium above the regular rate, not the whole overtime pay. "
            "For the 2025 and 2026 Schedule 1-A Part III deduction: up to $12,500 ($25,000 "
            "married filing jointly), reduced by $100 per whole $1,000 of modified "
            "AGI over $150,000 ($300,000 MFJ); married filing separately cannot "
            "claim it. Enters Form 1040 line 13b. 2025 and 2026. A nonzero value for an "
            "earlier year raises ValueError."
        ),
    )
    vehicle_loan_interest: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Qualified passenger vehicle loan interest paid (Schedule 1-A line 23, "
            "the column (iii) total: loans after 2024 for a new, US-assembled "
            "personal-use vehicle, net of any interest deducted on Schedule C, E or "
            "F). For the 2025 and 2026 Schedule 1-A Part IV deduction: up to $10,000, reduced "
            "by $200 per $1,000 (or part of $1,000) of modified AGI over $100,000 "
            "($200,000 married filing jointly). Married filing separately may claim "
            "it. Enters Form 1040 line 13b. 2025 and 2026. A nonzero value for an "
            "earlier year raises ValueError."
        ),
    )
    filer_65_or_older: bool = Field(
        default=False,
        description=(
            "The filer was 65 or older at the end of the year (born before January "
            "2, 1960 for 2024; January 2, 1961 for 2025, January 2, 1962 for 2026). Adds the additional "
            "standard deduction for age ($1,950 Single or Head of household / $1,550 "
            "married filing jointly or separately or qualifying surviving spouse "
            "for 2024; $2,000 / $1,600 for 2025; OTS applies its own year's chart for "
            "2018-2023) and, for 2025 and 2026, the Schedule 1-A senior "
            "deduction: $6,000 reduced by 6% of modified AGI over $75,000 ($150,000 "
            "married filing jointly), not for married filing separately. The senior "
            "deduction assumes a valid Social Security number for each person claiming it. "
            "It is taken with either the standard or itemized deduction and "
            "is added back for the AMT. A filer who can be claimed as a dependent "
            "takes the box on line 4b of the Standard Deduction Worksheet for "
            "Dependents (see filer_claimable_as_dependent). The NJ graph adds the $1,000 NJ-1040 line 7 exemption, as "
            "OTS NJ does. The IL graph also adds the $1,000 age-65 exemption allowance, "
            "subject to its federal-AGI limit. The MS graph adds the $1,500 "
            "age exemption before the MFS half-share rule. The VA graph adds the "
            "$800 Form 760 exemption and the income-based age deduction; VA "
            "married filing separately with either age box is refused."
        ),
    )
    spouse_65_or_older: bool = Field(
        default=False,
        description=(
            "The spouse was 65 or older at the end of the year (see "
            "filer_65_or_older). Married filing jointly: adds the spouse's "
            "additional standard deduction and, for 2025 and 2026, the spouse's senior "
            "deduction. Married filing separately: adds only the spouse's additional "
            "standard deduction, which the IRS allows when the spouse had no income, "
            "is not filing and cannot be claimed as a dependent; the senior "
            "deduction is not allowed. Any other filing status has no spouse box, "
            "so True raises ValueError. The IL graph adds the spouse's $1,000 "
            "age allowance only for MFJ, subject to its federal-AGI limit. "
            "The MS graph counts the spouse's $1,500 age exemption for MFJ "
            "and MFS, applying the form's half-share rule for MFS. On a Maine "
            "MFS return the spouse's box also needs dependent_exemptions for the "
            "spouse's exemption (see spouse_blind)."
        ),
    )
    filer_blind: bool = Field(
        default=False,
        description=(
            "The filer was blind at the end of the year: totally blind, or an eye "
            "doctor certifies no better than 20/200 in the better eye with glasses "
            "or contact lenses, or a field of vision of 20 degrees or less. Adds the "
            "additional standard deduction for blindness, one box on the same chart "
            "as filer_65_or_older ($1,950 Single or Head of household / $1,550 "
            "married filing jointly or separately or qualifying surviving spouse "
            "for 2024; $2,000 / $1,600 for 2025; OTS applies its own year's chart "
            "for 2018-2023). It does not earn the 2025 and 2026 Schedule 1-A senior "
            "deduction, which is for age only. A filer who can be claimed as a "
            "dependent takes the box on line 4b of the Standard Deduction "
            "Worksheet for Dependents (see filer_claimable_as_dependent). "
            "Maine counts it as a blind box of its own standard deduction "
            "(Form 1040ME line 17). No other state return applies its own "
            "blindness exemptions, deductions or credits automatically from the "
            "blind flags. Where tenforty knows the "
            "state has one, "
            "result.assumptions records that provision as not applied; for a "
            "state-year whose provisions were not researched it records "
            "state.blindness.provision_not_researched instead (no served "
            "state-year does now). In HI, IN, MD, NJ and, for 2024, LA a "
            "dependent_exemptions total that includes the blind exemption applies "
            "it; see dependent_exemptions for what that total is in HI and LA."
        ),
    )
    spouse_blind: bool = Field(
        default=False,
        description=(
            "The spouse was blind at the end of the year (see filer_blind). "
            "Married filing jointly: adds the spouse's additional standard "
            "deduction for blindness. Married filing separately: adds it too, which "
            "the IRS allows when the spouse had no income, is not filing and cannot "
            "be claimed as a dependent. Any other filing status has no spouse box, "
            "so True raises ValueError, as for spouse_65_or_older. Maine counts "
            "the spouse's box on Form 1040ME line 17 too; on a Maine "
            "married-filing-separately return that requires the spouse's "
            "exemption, which line 13 counts only when dependent_exemptions, "
            "rounded to whole dollars, reaches the two-exemption total (10000 "
            "for 2024, 10300 for 2025); until then "
            "result.assumptions reports "
            "me.form_1040me.line_13.spouse_exemption_not_included."
        ),
    )
    filer_self_employment_income: float | None = Field(
        default=None,
        description=(
            "On a Married/Joint return, the filer's own net profit or loss from "
            "self-employment (their Schedule C line 31), for their own Schedule SE. "
            "Pass it with spouse_self_employment_income (both or neither; zero "
            "allowed) instead of self_employment_income: each spouse then has their "
            "own Schedule SE, with their own $400 floor and Social Security wage "
            "base, and the return combines the two (Schedule 2 line 4, Schedule 1 "
            "line 15, Form 8959 line 8). Every other reader of business income, "
            "Schedule 1 line 3 and the state returns included, takes the sum. "
            "Form 8995 lists the two businesses and subtracts each spouse's "
            "deductible half of self-employment tax from that spouse's business. "
            "Graph backend, 2024-2026 only; OTS refuses it. None: not supplied."
        ),
    )
    spouse_self_employment_income: float | None = Field(
        default=None,
        description=(
            "On a Married/Joint return, the spouse's own net profit or loss from "
            "self-employment, for the spouse's own Schedule SE (see "
            "filer_self_employment_income)."
        ),
    )
    filer_social_security_wages: float | None = Field(
        default=None,
        ge=0.0,
        description=(
            "With filer_self_employment_income: the filer's own wages subject to "
            "Social Security tax (W-2 box 3 plus box 7 for every W-2 the filer "
            "received), which fill the filer's Social Security wage base before "
            "self-employment earnings do (Schedule SE line 8a). Not W-2 box 1, "
            "and never taken from the other spouse's wages. When w2_income is "
            "nonzero both spouses' amounts are required, zero allowed; with no "
            "w2_income an omitted amount is 0."
        ),
    )
    spouse_social_security_wages: float | None = Field(
        default=None,
        ge=0.0,
        description=(
            "With spouse_self_employment_income: the spouse's own W-2 box 3 plus "
            "box 7, for the spouse's Schedule SE line 8a (see "
            "filer_social_security_wages)."
        ),
    )
    filer_claimable_as_dependent: bool = Field(
        default=False,
        description=(
            "Someone else can claim the filer as a dependent (the Form 1040 "
            '"Someone can claim you as a dependent" box). The basic standard '
            "deduction is then the Standard Deduction Worksheet for Dependents: "
            "the larger of earned income plus $450 and $1,300 for 2024 ($450 and "
            "$1,350 for 2025), but no more than the basic amount for the filing "
            "status, plus the age and blindness boxes in full. Earned income is "
            "Form 1040 line 1z and Schedule 1 lines 3, 6 and 8r, less the "
            "deductible part of self-employment tax (Schedule 1 line 15); from "
            "the public inputs, w2_income plus self_employment_income less half "
            "the self-employment tax. Itemizing under standard_or_itemized='Auto' "
            "compares Schedule A with the limited amount. Applied on the graph "
            "for 2024-2026. OTS has no such worksheet: an OTS return (2018-2023) "
            "is refused with UnsupportedInputError where the worksheet would "
            "lower the deduction (w2_income, plus any self-employment loss, plus "
            "the add-on below the basic amount) and computed otherwise, since the "
            "worksheet then gives the full amount. A filer who can be claimed "
            "cannot claim dependents, so a positive num_dependents raises "
            "ValueError, as does eitc_eligible=True with num_eitc_children=0, "
            "whose conditions include being nobody's dependent. Not on "
            "Widow(er): the worksheet gives no amount for a qualifying surviving "
            "spouse, so True raises ValueError there. result.assumptions records "
            "federal.form_8615.not_applied when the unearned-income inputs are "
            "over the year's Form 8615 threshold and filer_65_or_older is not "
            "True (Form 8615, the tax on certain children's unearned income, is "
            "not computed) and, on a joint return with tax, "
            "federal.dependent_filer.joint_return_with_tax. A state's own rule "
            "for a dependent filer is not applied: each return for a state with "
            "an income tax records "
            "state.claimable_dependent.follows_federal_figure where the state "
            "reads the federal deduction or taxable income, and "
            "state.claimable_dependent.provision_not_researched otherwise; a "
            "state without an income tax records nothing."
        ),
    )
    spouse_claimable_as_dependent: bool = Field(
        default=False,
        description=(
            "On a Married/Joint return, someone else can claim the spouse as a "
            'dependent ("Someone can claim your spouse as a dependent"). The '
            "worksheet applies to a joint return if either spouse can be "
            "claimed, with the joint basic amount and both spouses' earned "
            "income; see filer_claimable_as_dependent. On any other filing "
            "status the spouse's status does not enter the filer's worksheet "
            "(it applies 'if someone can claim you, or your spouse if filing "
            "jointly'), so True raises ValueError."
        ),
    )
    social_security_benefits: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Enter benefits only once. Net Social Security and tier 1 railroad retirement benefits: the "
            "total of box 5 of every Form SSA-1099 and RRB-1099 (on a joint "
            "return, both spouses' benefits), Form 1040 line 6a. The taxable "
            "part, line 6b, is computed with the Social Security Benefits "
            "Worksheet in the Form 1040 instructions, and a married-filing-"
            "separately return with benefits requires lived_with_spouse. Not "
            "handled: a repayment larger than the benefits (box 5 negative), "
            "the lump-sum election for benefits for an earlier year (line 6c), "
            "and Forms 2555, 4563 or 8815, excluded adoption benefits or "
            "Puerto Rico income, which need Pub. 915's worksheet; see "
            "docs/coverage.md. Graph backend, 2024-2026; OTS refuses a nonzero "
            "value. For 2024 and 2025 the AZ, CA, IL, IN, ME, NC, NY, OH, OR and VA graphs subtract "
            "the federal taxable amount on line 6b. Enter benefits only once."
        ),
    )
    ira_distributions: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Total IRA distributions, Form 1099-R box 1 (Form 1040 line 4a). "
            "A positive amount requires taxable_ira_distributions; tenforty "
            "never assumes a distribution is fully taxable. Graph backend, "
            "2024-2026; OTS refuses a nonzero value."
        ),
    )
    taxable_ira_distributions: float | None = Field(
        default=None,
        ge=0.0,
        description=(
            "The taxable part of ira_distributions (Form 1040 line 4b): the "
            "whole distribution when it is fully taxable, otherwise the amount "
            "after Form 8606 basis, a rollover, a qualified charitable "
            "distribution or a qualified Roth distribution, worked out by the "
            "caller. Required when ira_distributions is positive (0 is allowed); "
            "must not exceed it, and a value without ira_distributions is "
            "refused. The distributions are taken to be made at age 59 1/2 or "
            "older with no additional tax on early distributions (Form 5329), "
            "which is recorded in assumptions."
        ),
    )
    pensions: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Total pension and annuity payments, Form 1099-R box 1 (Form 1040 "
            "line 5a). A positive amount requires taxable_pensions. Graph "
            "backend, 2024-2026; OTS refuses a nonzero value."
        ),
    )
    taxable_pensions: float | None = Field(
        default=None,
        ge=0.0,
        description=(
            "The taxable part of pensions (Form 1040 line 5b): usually Form "
            "1099-R box 2a; when the 1099-R shows no taxable amount, the "
            "caller works it out (Simplified Method or General Rule). Required "
            "when pensions is positive (0 is allowed); must not exceed it, and "
            "a value without pensions is refused. Taken to be paid at age "
            "59 1/2 or older with no additional tax, recorded in assumptions."
        ),
    )
    unemployment_compensation: float = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Unemployment compensation, Form 1099-G box 1, less any repayment "
            "in the same year and, for a filer who does not itemize, any "
            "contributions to a governmental unemployment program (Schedule 1 "
            "line 7). Do not also include it in schedule_1_income: tenforty "
            "cannot tell the two apart and would count it twice. Graph backend, "
            "2024-2026; OTS refuses a nonzero value."
        ),
    )
    lived_with_spouse: bool | None = Field(
        default=None,
        description=(
            "Married/Sep only: whether the filer lived with the spouse at any "
            "time during the year. True makes the Social Security base amount "
            "$0 (85% of the worksheet's line 7 is taxable, up to 85% of the "
            "benefits) and bars the credit for the elderly (Schedule R); "
            "False (lived apart all year) gives the $25,000 base amount and "
            "Schedule R box 8. Required, with no default, on a Married/Sep "
            "return with social_security_benefits, and on a Married/Sep "
            "return with filer_65_or_older whose credit for the elderly would "
            "be positive if the filer lived apart. Any other filing status "
            "raises ValueError."
        ),
    )
    state_adjustment: float = Field(
        default=0.0,
        description=(
            "Deprecated legacy escape hatch; avoid in new code. Its meaning depends "
            "on the state and the backend, and a nonzero value emits a "
            "DeprecationWarning (tenforty-yu51). OTS CA: Schedule CA Part II "
            "itemized-deduction addition (CA540_P2_Add_6). Graph CA refuses a nonzero "
            "value; California itemized deductions go in "
            "state_facts.CA(itemized_deductions=...). Graph AL: the Form 40 standard "
            "deduction amount (al_40_L12_std). Everywhere else OTS ignores it and "
            "the graph refuses it. Named single-meaning inputs will replace it "
            "(tenforty-tj2.1, tenforty-tj2.2)."
        ),
    )
    incentive_stock_option_gains: float = Field(
        default=0.0,
        description=(
            "Bargain element of incentive stock options exercised and held "
            "(Form 6251 line 2i), an AMT adjustment federally. The estimate excludes "
            "any prior-year minimum tax credit from Form 8801. The PA graph adds "
            "it to PA-40 line 1a compensation, where PA taxes the spread at "
            "exercise (PA Personal Income Tax Guide, Gross Compensation), and "
            "refuses a negative value."
        ),
    )
    dependent_exemptions: float = Field(
        default=0.0,
        description=(
            "State exemption dollars, not a dependent count. The IL, MS, OH and OR "
            "graphs do not map this field; use num_dependents for IL personal/dependent "
            "allowances, MS additional exemptions, OH exemptions/credit and the OR "
            "regular exemption credit. "
            "For NJ the effective total is max(lines 6, 7, 10 and 11 as the "
            "inputs establish them, explicit total): pass the line 13 total to "
            "add lines 8, 9 or 12. For VA, HI, IN, KS, "
            "MD, ME, VT, and LA 2024 graph returns, this is the total including the "
            "mandatory personal and spouse baseline (and KS's head-of-household "
            "extra), not additional-only dollars. For VA it is the Form 760 "
            "Section A total; the graph already counts $930 per num_dependents, "
            "so the explicit total applies only when larger. The effective total is "
            "max(baseline, explicit total); an omitted or below-baseline amount "
            "receives the baseline. For IN, KS, MD and VT the total must include "
            "dependents' exemptions; num_dependents is not mapped there, except "
            "that IN computes them from num_dependents and two state facts "
            "and refuses both together. For HI it is the final Form N-11 line 25 "
            "total, dependents included, except that a blind, deaf or disabled "
            "filer or spouse claiming the $7,000 disability exemption takes it in "
            "place of that person's personal exemption, and then neither "
            "dependents' exemptions nor the disabled person's age exemption are "
            "added; a non-disabled spouse's personal and age exemptions still "
            "count (N-11 instructions p. 20: at most $7,000 for one person, "
            "$8,144 with a non-disabled spouse under 65, $9,288 with one 65 or "
            "older, $14,000 if both are disabled). For LA 2024 it is the full "
            "exemption dollar total, the $4,500 (Single, Married/Sep) or $9,000 "
            "base included, never a line 6F count or the $1,000 additional "
            "amounts alone. On a separate return, add a spouse's blind or "
            "disability amount only if the state's rules allow it for that "
            "spouse, not because the federal spouse box is checked. For ME the "
            "explicit total is the pre-phase-out amount (worksheet line 6); the graph "
            "then applies the income phase-out, so do not pass an already-phased "
            "figure. For MD the baseline follows the Chart 10A federal-AGI tiers. An "
            "explicit MD total is the final Form 502 Line 19 amount after Chart 10A: "
            "the caller tiers the taxpayer, spouse and dependent amounts by federal "
            "AGI before supplying it, and adds any $1,000 age/blind exemptions "
            "unreduced. The library does not reduce an explicit total again, so the "
            "caller must recompute it whenever federal AGI changes. HI, ME and VT "
            "returns where the filer or spouse can be claimed as another's dependent "
            "(a total below the baseline) are unsupported. Maryland "
            "dependent-taxpayer filers, whose exemption is $0, are unsupported. Other "
            "state/year and backend support varies. OTS maps it for no state or "
            "year, and refuses a nonzero value."
        ),
    )

    @computed_field  # type: ignore[prop-decorator]
    @property
    def ma_contribution_deduction(self) -> float:
        """Massachusetts Form 1 line 11a for the OTS MA_1 form.

        Line 11 is the Social Security and Medicare paid, "not more than $2,000"
        per person (2024 instructions PDF p.10, 2025 PDF p.11; M.G.L. c.62
        3.B(a)(3)-(4)). For W-2 wages that is 6.2% + 1.45% = 7.65% of wages; the
        $2,000 cap binds near $26,144 of wages, below every year's Social
        Security wage base, so the base never enters. `w2_income` is a household
        aggregate, so a joint return takes the one-earner reading (all on 11a),
        as `schedule_se_ss_wages` does and as the graph's line 11 does; a two-earner
        couple is then at most $100 high, or $180 once the 4% surtax applies.

        For 2024 and 2025, self-employment tax counts toward the same $2,000 (the
        DOR line 11 instruction, derivation ambiguity 1 in docs/validation/
        derivations/ma-2024-2025.md): 15.3% of 92.35% of net earnings. The wage
        base never enters, because wages or earnings past it already exceed the
        cap. Earlier years' instructions are not verified here, and MA_1 delivers
        no self-employment income for them, so they keep the wage-only figure.
        The whole-dollar rounding the 2024 and 2025 return requires is likewise
        applied to those years only.
        """
        wage_tax = 0.0765 * max(0.0, float(self.w2_income))
        counts_self_employment_tax = (
            self.year.value >= 2024 and self.self_employment_income * 0.9235 >= 400.0
        )
        self_employment_tax = (
            0.153 * 0.9235 * float(self.self_employment_income)
            if counts_self_employment_tax
            else 0.0
        )
        deduction = min(2_000.0, wage_tax + self_employment_tax)
        if self.year.value < 2024:
            return deduction
        return float(
            Decimal(str(deduction)).quantize(
                Decimal(1), ROUND_HALF_UP, context=DECIMAL_CONTEXT
            )
        )

    @computed_field  # type: ignore[prop-decorator]
    @property
    def ma_interest_and_dividends(self) -> float:
        """Massachusetts Form 1 line 20, the Schedule B interest and dividends.

        OTS MA_1 reads line 20 as one amount and floors it at zero. Interest and
        dividends are taxed at 5% on line 21 (M.G.L. c.62 4(a)(2)). Gains are not
        mapped: OTS has no Schedule B or D, and its No Tax Status worksheet takes
        line 20 but no gain.
        """
        return float(self.taxable_interest) + float(self.ordinary_dividends)

    @property
    def splits_self_employment(self) -> bool:
        """Whether self-employment income is given per spouse (one Schedule SE each)."""
        return self.filer_self_employment_income is not None

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_se_filer_profit(self) -> float:
        """The filer's Schedule SE line 2 and Form 8995 line 1 business.

        The household self_employment_income, or the filer's own amount when the
        caller splits self-employment income by owner.
        """
        if self.filer_self_employment_income is not None:
            return float(self.filer_self_employment_income)
        return float(self.self_employment_income)

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_se_ss_wages(self) -> float:
        """The filer's own W-2 social security wages, for Schedule SE line 8a.

        Line 8a feeds line 9 — what is LEFT of the social security wage base ($168,600
        in 2024) once the filer's own wages are counted — and line 9 caps the 12.4% OASDI
        charge on line 10. Leaving 8a empty charges that 12.4% on self-employment earnings
        the filer's wages have already carried past the base.

        `w2_income` is a HOUSEHOLD aggregate, but Schedule SE is a per-person form. For
        Married/Joint we cannot tell whose wages are whose, so this stays zero and the full
        OASDI charge stands — the conservative reading, and the behaviour that
        `test_se_tax_mfj_w2_above_ss_base` locks in. Every other filing status has exactly
        one person, so the aggregate simply IS that person's wages.

        Zero when there is no self-employment income, so that this never causes Schedule SE
        to be resolved or evaluated for a return that would not otherwise have filed one.

        When the caller splits self-employment income by owner, it is the filer's own
        covered wages, filer_social_security_wages (0 when omitted).
        """
        if self.splits_self_employment:
            return float(self.filer_social_security_wages or 0.0)
        if not self.self_employment_income:
            return 0.0
        if self.filing_status == OTSFilingStatus.MARRIED_JOINT:
            return 0.0
        return float(self.w2_income)

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_se_split(self) -> float:
        """1 when self-employment income and covered wages are given per spouse; else 0."""
        return 1.0 if self.splits_self_employment else 0.0

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_8812_qualifying_children(self) -> int:
        """Child tax credit qualifying children, Schedule 8812 line 4.

        num_ctc_dependents, or every dependent when it is unset.
        """
        if self.num_ctc_dependents is None:
            return self.num_dependents
        return self.num_ctc_dependents

    @property
    def eic_answers_supplied(self) -> bool:
        """Whether the caller has started answering the credit questions."""
        return any(
            value is not None
            for value in (
                self.eitc_eligible,
                self.num_eitc_children,
                self.apart_last_six_months,
                self.separation_agreement_or_decree,
                self.separate_homes_at_year_end,
            )
        )

    @property
    def separate_eic_route(self) -> str | None:
        """Rule 3 route, decisive bar, or first unresolved fact for separate filers."""
        if self.filing_status != OTSFilingStatus.MARRIED_SEPARATE:
            return None
        return separate_parent_route(
            self.num_eitc_children,
            self.apart_last_six_months,
            self.separation_agreement_or_decree,
            self.separate_homes_at_year_end,
        )

    @property
    def missing_eic_fact(self) -> str | None:
        """First answer that could determine eligibility before the income tests."""
        route = self.separate_eic_route
        if self.eitc_eligible is False or route in ("no_child", "barred"):
            return None
        if self.eitc_eligible is None:
            return "eitc_eligible"
        if self.num_eitc_children is None:
            return "num_eitc_children"
        return None if route in (None, "apart", "document") else route

    @property
    def eitc_determined(self) -> bool:
        """Whether the inputs establish the earned income credit (see eitc_eligible)."""
        return self.missing_eic_fact is None

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_eic_qualifying_children(self) -> int:
        """EIC qualifying children (Schedule EIC line 1), 0 when not determined."""
        if self.eitc_eligible is None or self.num_eitc_children is None:
            return 0
        return self.num_eitc_children

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_eic_eligible(self) -> float:
        """Bind the stated eligibility and child count. Schedule EIC tests separation separately."""
        return float(self.eitc_eligible is True and self.num_eitc_children is not None)

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_8812_other_dependents(self) -> int:
        """Dependents who get the credit for other dependents, Schedule 8812 line 6."""
        return self.num_dependents - self.schedule_8812_qualifying_children

    @computed_field  # type: ignore[prop-decorator]
    @property
    def oh_exemption_count(self) -> int:
        """Ohio IT 1040 line 4 exemptions: filer and spouse by status, plus dependents."""
        taxpayer_and_spouse = (
            2 if self.filing_status == OTSFilingStatus.MARRIED_JOINT else 1
        )
        return taxpayer_and_spouse + self.num_dependents

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_a_other_deductions(self) -> float:
        """Schedule A line 6 as OTS receives it: none when Standard is forced.

        OTS has no switch that forces the standard deduction; it takes the
        larger unless itemizing is forced, so an empty Schedule A forces it.
        Line 6 sits outside the line 5e cap and is added back for the AMT
        (Form 6251 line 2a is line 7, line 5e plus line 6), so it carries the
        part of federal_itemized the AMT does not allow, and the legacy
        aggregate whole.
        """
        if self.standard_or_itemized == OTSDeductionType.STANDARD:
            return 0.0
        if self.federal_itemized is not None:
            return self.federal_itemized.regular_tax - self.federal_itemized.amt
        return self.itemized_deductions

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_a_other_itemized(self) -> float:
        """Schedule A line 16 as OTS receives it: the AMT-allowed federal_itemized.

        Line 16 enters line 17 and is not added back for the AMT, so with line
        6 above the regular tax deducts regular_tax and the AMT allows amt.
        """
        if (
            self.standard_or_itemized == OTSDeductionType.STANDARD
            or self.federal_itemized is None
        ):
            return 0.0
        return self.federal_itemized.amt

    @field_validator("year", mode="wrap")
    @classmethod
    def validate_year(
        cls, value: object, handler: ValidatorFunctionWrapHandler
    ) -> OTSYear | FederalYear:
        """Keep a single public year error across the two year enums."""
        try:
            return handler(value)
        except ValidationError:
            years = [str(year.value) for year in (*OTSYear, *FederalYear)]
            expected = f"{', '.join(years[:-1])} or {years[-1]}"
            raise PydanticKnownError("enum", {"expected": expected}) from None

    @model_validator(mode="after")
    def refuse_two_itemized_representations(self) -> "TaxReturnInput":
        """One authoritative amount: federal_itemized or the legacy scalar."""
        if self.federal_itemized is not None and self.itemized_deductions != 0:
            raise ValueError(
                "Pass federal_itemized or the deprecated itemized_deductions, not "
                f"both (itemized_deductions={self.itemized_deductions!r})."
            )
        return self

    @computed_field  # type: ignore[prop-decorator]
    @property
    def schedule_a_state_and_local_taxes(self) -> float:
        """state_and_local_taxes as OTS receives it: none when Standard is forced."""
        if self.standard_or_itemized == OTSDeductionType.STANDARD:
            return 0.0
        return self.state_and_local_taxes

    @model_validator(mode="after")
    def refuse_more_ctc_dependents_than_dependents(self) -> "TaxReturnInput":
        """num_ctc_dependents counts a subset of num_dependents."""
        if (
            self.num_ctc_dependents is not None
            and self.num_ctc_dependents > self.num_dependents
        ):
            raise ValueError(
                f"num_ctc_dependents={self.num_ctc_dependents} exceeds "
                f"num_dependents={self.num_dependents}: num_dependents is the total "
                "number of dependents, and the child tax credit children are among "
                "them."
            )
        return self

    @model_validator(mode="after")
    def refuse_inputs_the_year_lacks(self) -> "TaxReturnInput":
        """Reject Schedule 1-A amounts before 2025 and a spouse box without a spouse."""
        first_year = SCHEDULE_1A_FIRST_YEAR
        if self.year.value < first_year:
            for name in SCHEDULE_1A_INPUTS:
                if getattr(self, name):
                    raise ValueError(
                        f"{name} feeds Schedule 1-A, which first exists for "
                        f"{first_year} (P.L. 119-21); {self.year.value} has no such "
                        f"deduction. Pass {name}=0 for {self.year.value}."
                    )
        for name in ("spouse_65_or_older", "spouse_blind"):
            if getattr(self, name) and self.filing_status not in _SPOUSE_BOX_STATUSES:
                raise ValueError(
                    f"{name} applies only to Married/Joint and Married/Sep; "
                    f"filing status {self.filing_status.value!r} has no spouse box."
                )
        return self

    @property
    def claimable_as_dependent(self) -> bool:
        """Whether the Standard Deduction Worksheet for Dependents applies.

        It applies "if someone can claim you, or your spouse if filing jointly,
        as a dependent" (Form 1040 instructions, line 12).
        """
        return self.filer_claimable_as_dependent or (
            self.spouse_claimable_as_dependent
            and self.filing_status == OTSFilingStatus.MARRIED_JOINT
        )

    @model_validator(mode="after")
    def refuse_dependent_filer_conflicts(self) -> "TaxReturnInput":
        """Reject what a return claimable as a dependent cannot have."""
        if (
            self.spouse_claimable_as_dependent
            and self.filing_status != OTSFilingStatus.MARRIED_JOINT
        ):
            raise ValueError(
                "spouse_claimable_as_dependent applies only to Married/Joint: the "
                "Standard Deduction Worksheet for Dependents applies 'if someone "
                "can claim you, or your spouse if filing jointly', so on filing "
                f"status {self.filing_status.value!r} the spouse's status does not "
                "enter this return."
            )
        if (
            self.filer_claimable_as_dependent
            and self.filing_status == OTSFilingStatus.WIDOW_WIDOWER
        ):
            raise ValueError(
                "filer_claimable_as_dependent is not supported for Widow(er): the "
                "Standard Deduction Worksheet for Dependents gives a basic amount "
                "only for single or married filing separately, married filing "
                "jointly and head of household, not for a qualifying surviving "
                "spouse."
            )
        if not self.claimable_as_dependent:
            return self
        flag = (
            "filer_claimable_as_dependent"
            if self.filer_claimable_as_dependent
            else "spouse_claimable_as_dependent"
        )
        if self.num_dependents > 0:
            raise ValueError(
                f"{flag}=True with num_dependents={self.num_dependents}: a filer "
                "who can be claimed as a dependent, or whose spouse can on a joint "
                "return, cannot claim any dependents (Form 1040 instructions, "
                "Who Qualifies as Your Dependent, Steps 2 and 4). Pass num_dependents=0, or the flag False if "
                "nobody can claim you."
            )
        if self.eitc_eligible is True and self.num_eitc_children == 0:
            raise ValueError(
                f"{flag}=True with eitc_eligible=True and num_eitc_children=0: "
                "eitc_eligible asserts that a filer with no qualifying child is "
                "nobody's dependent (Pub 596 Rule 12; Form 1040 instructions, "
                "line 27, Step 4), so the two contradict. Pass eitc_eligible=False."
            )
        return self

    @model_validator(mode="after")
    def refuse_special_rate_gains_beyond_long_term_gain(self) -> "TaxReturnInput":
        """collectibles_gain and unrecaptured_section_1250_gain are parts of long_term_capital_gains.

        The amounts are compared exactly as the decimals written, so 0.16 +
        1.48 fits in 1.64 although the binary float sum is 1.6400000000000001.
        Fractions keep the comparison independent of the caller's decimal
        context (precision, rounding and traps).
        """
        special = Fraction(str(self.collectibles_gain)) + Fraction(
            str(self.unrecaptured_section_1250_gain)
        )
        if special > 0 and special > Fraction(str(self.long_term_capital_gains)):
            raise ValueError(
                f"collectibles_gain={self.collectibles_gain!r} + "
                f"unrecaptured_section_1250_gain={self.unrecaptured_section_1250_gain!r} "
                f"exceeds long_term_capital_gains={self.long_term_capital_gains!r}: "
                "both are parts of the long-term gain, which must include them."
            )
        return self

    @model_validator(mode="after")
    def split_self_employment_by_owner(self) -> "TaxReturnInput":
        """Check the per-spouse pair and make the household total their sum.

        The household self_employment_income every other reader sees becomes
        the exact sum of the two amounts' decimal readings, rounded once to a
        float, as the manifest's business-income normalization computes it.
        Fractions keep it independent of the caller's decimal context.
        Refusing a nonzero aggregate passed with the pair is the public API's
        job (refuse_aggregate_with_owner_split): a validated model carries the
        sum.
        """
        filer = self.filer_self_employment_income
        spouse = self.spouse_self_employment_income
        if filer is None and spouse is None:
            for name in SE_OWNER_WAGE_INPUTS:
                if getattr(self, name) is not None:
                    raise ValueError(
                        f"{name} applies only with filer_self_employment_income and "
                        "spouse_self_employment_income, which split self-employment "
                        "income by spouse on a Married/Joint return."
                    )
            return self
        if filer is None or spouse is None:
            missing = (
                "filer_self_employment_income"
                if filer is None
                else "spouse_self_employment_income"
            )
            raise ValueError(
                "Pass filer_self_employment_income and spouse_self_employment_income "
                f"together (zero allowed): {missing} is missing."
            )
        if self.filing_status != OTSFilingStatus.MARRIED_JOINT:
            raise ValueError(
                "filer_self_employment_income and spouse_self_employment_income apply "
                f"only to Married/Joint; filing status {self.filing_status.value!r} "
                "has one Schedule SE. Pass self_employment_income instead."
            )
        total = Fraction(repr(float(filer))) + Fraction(repr(float(spouse)))
        try:
            self.self_employment_income = float(total)
        except OverflowError:
            raise ValueError(
                "filer_self_employment_income plus spouse_self_employment_income "
                "is too large to represent."
            ) from None
        return self

    @model_validator(mode="after")
    def refuse_incomplete_retirement_income(self) -> "TaxReturnInput":
        """Each positive gross distribution needs its taxable part, within it."""
        for gross_name, taxable_name in RETIREMENT_DISTRIBUTION_PAIRS:
            gross = getattr(self, gross_name)
            taxable = getattr(self, taxable_name)
            if taxable is None:
                if gross > 0:
                    raise ValueError(
                        f"{taxable_name} is required when {gross_name} is positive "
                        f"({gross_name}={gross!r}): tenforty does not assume a "
                        "distribution is fully taxable. Pass the taxable amount "
                        "(Form 1099-R box 2a, or as worked out), 0 if none is "
                        "taxable."
                    )
                continue
            if taxable > 0 and gross == 0:
                raise ValueError(
                    f"{taxable_name}={taxable!r} has no {gross_name}: pass the "
                    f"gross distribution (Form 1099-R box 1) as {gross_name}."
                )
            if taxable > gross:
                raise ValueError(
                    f"{taxable_name}={taxable!r} exceeds {gross_name}={gross!r}: "
                    "the taxable amount is part of the gross distribution."
                )
        if (
            self.lived_with_spouse is not None
            and self.filing_status != OTSFilingStatus.MARRIED_SEPARATE
        ):
            raise ValueError(
                "lived_with_spouse applies only to Married/Sep; filing status "
                f"{self.filing_status.value!r} does not use it."
            )
        return self

    @model_validator(mode="after")
    def warn_deprecated_state_adjustment(self) -> "TaxReturnInput":
        """Warn on a nonzero state_adjustment, whose meaning is backend-specific."""
        if self.state_adjustment:
            warnings.warn(
                "state_adjustment is deprecated: its meaning depends on the state and "
                "the backend (CA: an itemized-deduction addition on OTS but an income "
                "addition on graph; AL graph: the standard deduction amount). See "
                "docs/migrating-to-graph-default.md.",
                DeprecationWarning,
                stacklevel=2,
            )
        return self

    @model_validator(mode="after")
    def ensure_ordinary_includes_qualified(self) -> "TaxReturnInput":
        """Handle case where only qualified dividends is provided."""
        # On the 1040, the "ordinary dividends" box, recently Line 3b, includes
        # qualified dividends, recently Line 3a, so we must ensure that ordinary
        # dividends is at least as much as qualified dividends. E.g. if only
        # qualified dividends is specified, ordinary dividends would be zero,
        # and that will give an incorrect result.
        if self.qualified_dividends > self.ordinary_dividends:
            if self.year.value == 2026:
                self._ordinary_before_lift = self.ordinary_dividends
            self._ordinary_raised = True
            self.ordinary_dividends = self.qualified_dividends
        return self


SPECIAL_RATE_GAIN_INPUTS = ("collectibles_gain", "unrecaptured_section_1250_gain")


# Rev. Proc. 2023-34 and 2024-40, pp. 15 and 17. Only joint returns
# double these amounts, even when the ordinary rates use the joint schedule.
BUSINESS_LOSS_LIMIT = {2024: 305_000, 2025: 313_000}
QBI_THRESHOLD = {2024: 191_950, 2025: 197_300}


def qbi_threshold(year: int, status: OTSFilingStatus) -> int:
    """Return the taxable income ceiling for Form 8995 before the QBI deduction."""
    return QBI_THRESHOLD[year] * (2 if status == OTSFilingStatus.MARRIED_JOINT else 1)


def require_released_amounts(
    tax_input: TaxReturnInput, row_index: int | None = None
) -> None:
    """Check released-year input limits before any backend error policy applies."""
    year = tax_input.year.value
    if year not in BUSINESS_LOSS_LIMIT:
        return

    def refuse(field: str, reason: str) -> None:
        prefix = "" if row_index is None else f"Row {row_index}: "
        raise UnsupportedInputError(
            f"{prefix}{field}: {reason}",
            code="unsupported_input",
            identifier=field,
            details={"row_index": row_index},
        )

    if tax_input.incentive_stock_option_gains < 0:
        refuse(
            "incentive_stock_option_gains",
            "Supply a nonnegative exercise adjustment for incentive stock options. This estimate cannot apply a negative adjustment.",
        )
    if year == 2025 and (tax_input.qualified_tips or tax_input.qualified_overtime):
        if Fraction(str(tax_input.qualified_tips)) + Fraction(
            str(tax_input.qualified_overtime)
        ) > Fraction(str(tax_input.w2_income)):
            refuse(
                "w2_income",
                "Wages must include all qualified_tips and qualified_overtime.",
            )

    # Form 461 line 2 uses both Schedule C amounts before half of SE tax.
    # Only known business profits can offset losses of uncertain character.
    if (
        min(
            tax_input.self_employment_income,
            tax_input.schedule_1_income,
            tax_input.rental_income,
        )
        >= 0
    ):
        return
    limit = BUSINESS_LOSS_LIMIT[year] * (
        2 if tax_input.filing_status == OTSFilingStatus.MARRIED_JOINT else 1
    )
    field = "self_employment_income"
    if tax_input.splits_self_employment:
        first, second = (
            tax_input.filer_self_employment_income,
            tax_input.spouse_self_employment_income,
        )
        net = Fraction(str(first)) + Fraction(str(second))
        field = (
            "filer_self_employment_income"
            if first < 0
            else "spouse_self_employment_income"
        )
    else:
        net = Fraction(str(tax_input.self_employment_income))
    capacity = limit + net
    if capacity < 0:
        refuse(
            field,
            f"The combined Schedule C loss exceeds the ${limit:,} limit. This estimate cannot apply the excess business loss adjustment on Form 461.",
        )
    capacity += min(0, Fraction(str(tax_input.schedule_1_income)))
    if capacity < 0:
        refuse(
            "schedule_1_income",
            "The business share of other losses for Form 461 is outside this estimate.",
        )
    if capacity + Fraction(str(tax_input.rental_income)) < 0:
        refuse(
            "rental_income",
            "This estimate excludes rental losses large enough to require a Form 461 adjustment if the rental is a trade or business.",
        )


def require_business_type(
    year: int,
    status: OTSFilingStatus,
    pre_qbi: float,
    net: float,
    row_index: int | None = None,
) -> None:
    """Check a missing service-business answer at the Form 8995 threshold."""
    threshold = qbi_threshold(year, status)
    if net > 0 and pre_qbi > threshold:
        prefix = "" if row_index is None else f"Row {row_index}: "
        raise UnsupportedInputError(
            f"{prefix}Taxable income before the QBI deduction exceeds ${threshold:,}. Supply qbi_is_sstb=True for a specified service trade or business or False otherwise.",
            code="required_fact",
            identifier="qbi_is_sstb",
            details={
                "row_index": row_index,
                "threshold": threshold,
                "missing": ["qbi_is_sstb"],
            },
        )


def require_modeled_special_rate_gains(tax_input: TaxReturnInput) -> None:
    """Refuse a special-rate gain beside a short-term capital loss.

    The 28% Rate Gain Worksheet (line 6) and the Unrecaptured Section 1250
    Gain Worksheet (line 15) charge a short-term loss against these gains
    before they reach Schedule D lines 18 and 19. That netting is not
    modeled, so such a return is refused rather than overtaxed.
    """
    special = {
        name: getattr(tax_input, name)
        for name in SPECIAL_RATE_GAIN_INPUTS
        if getattr(tax_input, name) > 0
    }
    if not special or tax_input.short_term_capital_gains >= 0:
        return
    given = ", ".join(f"{name}={value!r}" for name, value in special.items())
    raise UnsupportedInputError(
        f"tenforty cannot compute {given} with short_term_capital_gains="
        f"{tax_input.short_term_capital_gains!r}: the 28% Rate Gain Worksheet "
        "and the Unrecaptured Section 1250 Gain Worksheet reduce these gains by a "
        "short-term loss, and that netting is not modeled. Pass "
        "collectibles_gain=0 and unrecaptured_section_1250_gain=0 only if those "
        "worksheets reduce both to zero.",
        code="special_rate_gain_with_loss",
        identifier="short_term_capital_gains",
    )


def with_fields_set(
    tax_input: TaxReturnInput, supplied: Iterable[str]
) -> TaxReturnInput:
    """Copy a validated input with ``model_fields_set`` the fields the caller passed.

    A default the caller left out is then not an explicit value; an explicit 0
    or False still is. The values are copied as validated, not revalidated.
    """
    fields = TaxReturnInput.model_fields
    return TaxReturnInput.model_construct(
        _fields_set={name for name in supplied if name in fields},
        _ordinary_raised=tax_input._ordinary_raised,
        **{name: getattr(tax_input, name) for name in fields},
    )


TAX_RETURN_FLOAT_FIELDS = tuple(
    name
    for name, field in TaxReturnInput.model_fields.items()
    if field.annotation is float
)

FINITE_FLOAT_COLUMNS = TypeAdapter(dict[str, list[FiniteFloat]])


def canonical_json(value: object) -> str:
    """Deterministic project JSON: sorted keys, compact, UTF-8, no NaN.

    A stable serialization for metadata columns; not an RFC 8785 claim.
    """
    return json.dumps(
        value,
        sort_keys=True,
        separators=(",", ":"),
        ensure_ascii=False,
        allow_nan=False,
    )


class Assumption(BaseModel):
    """A convention that entered the selected engine's computation of a return.

    Recorded because no input supplied the value. ``id`` and ``value`` are
    semantic and stable; ``text`` explains and may be reworded. ``input_path``
    names the public input that would replace the convention, or is None when
    no such input exists yet. ``value`` is a JSON scalar.
    """

    model_config = ConfigDict(frozen=True, extra="forbid", strict=True)

    id: str
    state: str | None
    input_path: str | None
    value: bool | int | FiniteFloat | str | None
    text: str

    def to_json(self) -> str:
        """Canonical JSON of the complete record."""
        return canonical_json(self.model_dump())

    @classmethod
    def from_json(cls, encoded: str) -> "Assumption":
        """Decode a record written by ``to_json``."""
        return cls.model_validate_json(encoded)


class ProvisionalRateWarning(UserWarning):
    """A planning rate depends on draft IRS guidance."""


class MarginalRateResult(BaseModel):
    """One planning rate and the records for its return and direction."""

    model_config = ConfigDict(frozen=True, extra="forbid")
    rate: float
    assumptions: tuple[Assumption, ...]


class MarginalRatesResult(BaseModel):
    """Planning rates and the union of records for all available directions."""

    model_config = ConfigDict(frozen=True, extra="forbid")
    rates: dict[str, float | None]
    assumptions: tuple[Assumption, ...]


class SolveResult(BaseModel):
    """What ``solve_for_income(..., on_step="closer")`` found, with its miss.

    For 2026, the tolerance and residual use the shortest round-trip
    decimals of the public output and target. Neighbours are adjacent cents.
    The exact arithmetic description below applies to 2024 and 2025.

    ``value`` is the input; ``output_value`` is the output public evaluation
    reports at it, and ``residual`` is that output minus ``target`` (the
    nearest float to the exact difference). ``hit`` is True when the exact
    output is within ``tenforty.SOLVE_TOLERANCE`` of the target; ``step`` is
    then None. When the output steps over the target between two adjacent
    input values, ``hit`` is False, ``value`` is the one of the two whose
    output is closer to the target (the lower input on a tie), and ``step``
    holds both as ``((input, output), (input, output))``, lower input first.
    The two are the ends of the step the solve found; another input elsewhere
    can come closer. The outputs are floats and can coincide at very large
    magnitudes; ``residual`` and ``hit`` come from the exact difference.
    """

    model_config = ConfigDict(frozen=True, extra="forbid", strict=True)

    value: FiniteFloat
    output_value: FiniteFloat
    target: FiniteFloat
    residual: FiniteFloat
    hit: bool
    step: tuple[tuple[FiniteFloat, FiniteFloat], tuple[FiniteFloat, FiniteFloat]] | None


class ProvisionalSolveWarning(UserWarning):
    """A whole-cent solve depends on draft IRS guidance."""


class RefusedTrial(BaseModel):
    """A sampled income that supplied no output to the search."""

    model_config = ConfigDict(frozen=True, extra="forbid")
    axis: str
    income: float
    code: str | None
    identifier: str | None


class ProvisionalSolveResult(SolveResult):
    """Public 2026 evaluation at the selected income and both sides of a step."""

    assumptions: tuple[Assumption, ...]
    step_assumptions: tuple[tuple[Assumption, ...], tuple[Assumption, ...]] | None
    axis: str
    output: str
    search_range: tuple[float, float]
    sampled: tuple[float, ...]
    refusals: tuple[RefusedTrial, ...]
    guidance: str


class InterpretedTaxReturn(BaseModel):
    _federal_itemizes: bool | None = PrivateAttr(default=None)
    """Whether the engine's Form 1040 used Schedule A; None when not reported.
    Internal: it decides whether the legacy itemized convention was applied."""
    _reported_lines: tuple[str, ...] = PrivateAttr(default=())
    """Ids of the graph's line-conditional assumptions whose line was 1."""
    _net_qbi: float | None = PrivateAttr(default=None)
    """Form 8995's total qualified business income, net of the deductible
    halves of self-employment tax, on a return split by spouse; else None."""

    total_tax: float = 0.0

    federal_adjusted_gross_income: float = 0.0
    federal_effective_tax_rate: float | None = None
    federal_tax_bracket: float | None = None
    federal_taxable_income: float = 0.0
    federal_qbi_deduction: float = 0.0
    federal_amt: float = 0.0
    federal_income_tax: float = 0.0
    federal_se_tax: float = 0.0
    federal_niit: float = 0.0
    federal_additional_medicare_tax: float = 0.0
    federal_child_tax_credit: float = Field(
        default=0.0,
        description=(
            "Nonrefundable child tax credit plus credit for other dependents: "
            "Schedule 8812 line 14, entered on Form 1040 line 19. Already "
            "subtracted in federal_total_tax. Excludes the refundable additional "
            "child tax credit (line 28), which is a payment."
        ),
    )
    federal_earned_income_credit: float | None = Field(
        default=None,
        description=(
            "Earned income credit: Form 1040 line 27 (2025: line 27a), read from "
            "the EIC Table as the EIC worksheets direct. Refundable, so it is a "
            "payment, not part of federal_total_tax. None means not determined: "
            "on the graph backend, a required eligibility, separation or child "
            "count answer is missing; the OTS backend never reports it. 0 is a "
            "determined zero; NaN is a failed computation."
        ),
    )
    federal_total_tax: float = Field(
        default=0.0,
        description="Federal total tax after nonrefundable credits and before refundable credits and payments.",
    )

    state_adjusted_gross_income: float = 0.0
    state_taxable_income: float = 0.0
    state_total_tax: float = 0.0
    state_tax_bracket: float | None = None
    state_effective_tax_rate: float | None = None

    assumptions: tuple[Assumption, ...] | None = Field(
        default=(),
        description=(
            "Recorded state conventions that entered this computation because no "
            "input supplied them (see tenforty.state_facts). () when none was "
            "recorded, which is not a claim that the return makes no assumptions; "
            "None on a failed return."
        ),
    )

    @classmethod
    def failed(cls) -> "InterpretedTaxReturn":
        """Return a failed computation: every number NaN, never 0; no metadata."""
        return cls(**dict.fromkeys(NUMERIC_OUTPUT_FIELDS, math.nan), assumptions=None)

    @model_validator(mode="after")
    def compute_federal_income_tax(self) -> "InterpretedTaxReturn":  # noqa: D102
        if (
            "federal_income_tax" not in self.model_fields_set
            and self.federal_income_tax == 0.0
            and self.federal_total_tax > 0.0
        ):
            self.federal_income_tax = (
                self.federal_total_tax
                - self.federal_se_tax
                - self.federal_niit
                - self.federal_additional_medicare_tax
            )
        return self


def capital_gains(term: str, amount: float) -> str:
    """Generate OTS-compatible capital gains clause."""
    return (
        "CapGains-A/D",
        f"""
    0 various-{term}
    {amount} various-{term}
    ~ ~
    """,
    )


def _force_itemize(value):
    return ("A18", "Y" if value == "Itemized" else "N")


def _filer_65_box(value):
    return ("You_65+Over?", "Y" if value else "N")


def _oregon_regular_spouse_box(
    filing_status: OTSFilingStatus | str,
) -> tuple[str, str]:
    return (
        "CkL6bRegular",
        "Yes" if filing_status == OTSFilingStatus.MARRIED_JOINT else "No",
    )


def _oregon_filer_65_box(value: bool) -> tuple[str, str]:
    """OR-40 line 17a: $1,200 or $1,000 more standard deduction."""
    return ("CkL17a", "Yes" if value else "No")


def _oregon_spouse_65_box(value: bool) -> tuple[str, str]:
    """OR-40 line 17c; spouse_65_or_older is accepted only on married statuses."""
    return ("CkL17c", "Yes" if value else "No")


def _spouse_65_box(value):
    return ("Spouse_65+Over?", "Y" if value else "N")


def _filer_blind_box(value):
    return ("You_Blind?", "Y" if value else "N")


def _spouse_blind_box(value):
    return ("Spouse_Blind?", "Y" if value else "N")


def _absent_as_zero(line: str) -> Callable[[float | None], tuple[str, str]]:
    """Send an optional amount to an OTS line, an absent one as zero."""

    def to_line(value: float | None) -> tuple[str, str]:
        return (line, str(0.0 if value is None else value))

    return to_line


def _summed_line(line: str) -> Callable[[float], tuple[str, str]]:
    """Send a natural to a line OTS reads with GetLine, which sums every value.

    Several naturals mapped this way share the line; a plain string mapping
    would keep only the last.
    """

    def to_line(value: float) -> tuple[str, str]:
        return (line, str(value))

    return to_line


# NJ-1040 line 19 is net gains from disposition of property: Schedule NJ-DOP
# nets every sale with no short/long-term split, and the program enters a net
# loss as nothing (instructions, line 19). The federal gains are taken as the
# NJ gains; NJ-DOP basis, taxability and business-property differences are
# not modeled. Line 18 likewise takes self_employment_income (Schedule C net
# profit) without the NJ-BUS-1 adjustments or the NJ-BUS-2 calculation.
_NJ_DISPOSITION_GAINS = _summed_line("L19")


# NJ-1040 lines 10 and 11 are $1,500 per dependent child and per other
# dependent. The dependent count feeds them through the same split the federal
# child tax credit uses: num_ctc_dependents (every dependent when unset) to
# line 10, the remaining dependents to line 11. Both lines carry the same
# $1,500, so the tax does not depend on the split; a child 17 or older who is
# not a CTC child lands on line 11 though NJ calls it a child. Not modeled:
# line 12 (a further $1,000 for each dependent under 22 in full-time school),
# line 8 (blind/disabled) and line 9 (veteran) exemptions.
def _nj_filer_65_box(value):
    return ("YouOver65", "Y" if value else "N")


def _nj_spouse_65_box(value):
    return ("SpouseOver65", "Y" if value else "N")


# NJ-1040 line 7 is $1,000 for the filer and, on a joint return only, for the
# spouse; OTS ignores the spouse box for every other status, as the form does.
#
# Line 23 is net income from rents, royalties, patents and copyrights
# (Schedule NJ-BUS-1 Part IV line 4). OTS adds line 23 as given, but the form
# says a net loss is no entry and offsets no other income, so a loss is sent as
# nothing. NJ-BUS-1 adjustments to federal Schedule E are not modeled.
def _nj_rental_income(value: float) -> tuple[str, str]:
    return ("L23", str(max(value, 0.0)))


# PA-40 line 5 is net gain or loss from the sale of property: PA Schedule D
# nets every sale with no short/long-term split, and a net loss reduces no
# other class (PA-40 instructions, line 5). The household federal gains are
# taken as the PA gains, and line 4 takes self_employment_income (Schedule C
# net profit) unchanged. Not modeled: PA basis and Schedule C differences, and
# the joint-return rule that one spouse's class loss cannot offset the other's
# income, since the inputs are household totals.
_PA_PROPERTY_GAINS = _summed_line("L5")


def _state_filing_status(
    form_id: str,
    supported: frozenset[OTSFilingStatus],
    files_as: dict[OTSFilingStatus, OTSFilingStatus] | None = None,
    refusal_remedy: str = "",
) -> Callable[[str], tuple[str, str]]:
    """Map filing_status to a state template's Status line.

    Our filing-status values are the tokens OTS's parsers match, so a supported
    status passes through unchanged. ``files_as`` lowers a federal status the
    state form does not have to the state status its instructions prescribe.
    Anything else is refused here rather than reaching OTS, where it would
    either be priced under no status at all or abort with a bare exit code.
    """
    lowered = files_as or {}

    def status_line(filing_status: str) -> tuple[str, str]:
        status = OTSFilingStatus(filing_status)
        status = lowered.get(status, status)
        if status not in supported:
            accepted = ", ".join(sorted(s.value for s in supported | lowered.keys()))
            raise UnsupportedInputError(
                f"OTS {form_id} cannot compute filing status {status.value!r}; "
                f"it supports {accepted}.{refusal_remedy}"
            )
        return ("Status", status.value)

    return status_line


def _ma_adjusted_gross_income(ots_lines: dict[str, Any]) -> float:
    """MA AGI as the No Tax Status AGI worksheet computes it.

    Worksheet line 1 is Form 1 line 10 floored at zero (OTS computes it as
    ``ws[1] = NotLessThanZero(L[10])`` in every MA_1 year) and line 5 adds the
    Schedule B interest and dividends of Form 1 line 20, which line 21 taxes.
    Gains are left out because the OTS map refuses them (tenforty-r91.14).
    Schedule Y deductions and exempt bank interest are zero for every input the
    MA_1 input map sets. OTS fills the worksheet only for the statuses eligible
    for No Tax Status, but prints lines 10 and 20 for all of them.
    """
    return max(0.0, float(ots_lines["L10"])) + float(ots_lines.get("L20", 0.0))


_SINGLE_JOINT_SEPARATE = frozenset(
    {
        OTSFilingStatus.SINGLE,
        OTSFilingStatus.MARRIED_JOINT,
        OTSFilingStatus.MARRIED_SEPARATE,
    }
)

# Massachusetts Form 1 has no qualifying surviving spouse status, and such a
# filer may be Single or Head of Household there, which price differently; the
# graph refuses it too. MA_1 parses Widow(er) but its exemption switch has no
# case for it, so the personal exemption would fall to $0 silently.
_ma_filing_status = _state_filing_status(
    "MA_1",
    _SINGLE_JOINT_SEPARATE | {OTSFilingStatus.HEAD_OF_HOUSEHOLD},
    refusal_remedy=(
        " Massachusetts Form 1 has no qualifying surviving spouse status: pass "
        "the status Massachusetts rules give the filer, Single or Head_of_House "
        "(the graph backend refuses Widow(er) for the same reason)."
    ),
)

# Form 760 has Filing Status 1 (single), 2 (joint) and 3 (separate). A federal
# head of household fills in the Head of Household oval on Filing Status 1
# (2023-2025 Form 760 instructions, p. 8), and federal Single, Head of Household
# and Qualifying Widow(er) "must use Filing Status 1"
# (https://www.tax.virginia.gov/filing-status). Passed through, VA_760 would
# reject Widow(er) at parse time and Head_of_House at its standard deduction
# switch, exiting non-zero on either.
_va_filing_status = _state_filing_status(
    "VA_760",
    _SINGLE_JOINT_SEPARATE,
    files_as={
        OTSFilingStatus.HEAD_OF_HOUSEHOLD: OTSFilingStatus.SINGLE,
        OTSFilingStatus.WIDOW_WIDOWER: OTSFilingStatus.SINGLE,
    },
)

# PA-40 has Single (S), Married Filing Jointly (J) and Married Filing
# Separately (F). "You must file as single if on Dec. 31 ... You were not
# married" (2023-2025 PA-40 IN, Filing Status), which covers a federal head of
# household or qualifying surviving spouse. PA_40 would exit non-zero on
# Head_of_House; it reads Widow(er) as Single already. OTS prices no PA line by
# status, so the choice moves no OTS figure.
_pa_filing_status = _state_filing_status(
    "PA_40",
    _SINGLE_JOINT_SEPARATE,
    files_as={
        OTSFilingStatus.HEAD_OF_HOUSEHOLD: OTSFilingStatus.SINGLE,
        OTSFilingStatus.WIDOW_WIDOWER: OTSFilingStatus.SINGLE,
    },
)


def capital_gains_pre2021(term: str, year: int, amount: int) -> str:
    """Generate OTS-compatible capital gains clause, for pre-2021 returns."""
    if term == "short":
        start_date = f"01-01-{year}"
    else:
        start_date = f"01-01-{year - 1}"
    end_date = f"10-10-{year}"
    return (
        "CapGains-A/D",
        f"""
    0 {start_date}
    {amount} {end_date}
    """,
    )


_NATURAL_FORM_CONFIG = [
    # 2024
    {
        "year": 2024,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1a",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            # Form 1040 lines 2a, 4a-6a and Schedule 1 line 7; OTS computes line 6b
            # and reads line 2a only in its Social Security Benefits Worksheet.
            "tax_exempt_interest": "L2a",
            "social_security_benefits": "L6a",
            "ira_distributions": "L4a",
            "taxable_ira_distributions": _absent_as_zero("L4b"),
            "pensions": "L5a",
            "taxable_pensions": _absent_as_zero("L5b"),
            "unemployment_compensation": "S1_7",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            # Schedule A line 5d is reached through line 5a; OTS sums 5a-5c and
            # applies the line 5e cap to the sum.
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            "L11": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2024,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L13": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
            "self_employment_income": "L6a",
            "rental_income": "L7",
            "ma_interest_and_dividends": "L20",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2024,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "NC_D400",
        "input_map": {
            "filing_status": "Status",
        },
        "output_map": {
            "L6": "adjusted_gross_income",
            "L14": "taxable_income",
            "L15": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "NJ_1040",
        "input_map": {
            "filing_status": "Status",
            "w2_income": "L15",
            "taxable_interest": "L16a",
            "ordinary_dividends": "L17",
            "self_employment_income": "L18",
            "short_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "long_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "schedule_8812_qualifying_children": "L10",
            "schedule_8812_other_dependents": "L11",
            "filer_65_or_older": _nj_filer_65_box,
            "spouse_65_or_older": _nj_spouse_65_box,
            "rental_income": _nj_rental_income,
        },
        "output_map": {
            "L29": "adjusted_gross_income",
            "L39": "taxable_income",
            "L54": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "PA_40",
        "input_map": {
            "filing_status": _pa_filing_status,
            "w2_income": "L1a",
            "taxable_interest": "L2",
            "ordinary_dividends": "L3",
            "self_employment_income": "L4",
            "short_term_capital_gains": _PA_PROPERTY_GAINS,
            "long_term_capital_gains": _PA_PROPERTY_GAINS,
            "rental_income": "L6",
        },
        "output_map": {
            "L9": "adjusted_gross_income",
            "L11": "taxable_income",
            "L12": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "VA_760",
        "input_map": {"filing_status": _va_filing_status},
        "fed_import_map": {"L11": "L1"},
        "output_map": {
            "L9": "adjusted_gross_income",
            "L15": "taxable_income",
            "L18": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "OH_IT1040",
        "input_map": {"oh_exemption_count": "Exemptions"},
        "fed_import_map": {"L11": "L1"},
        "output_map": {
            "L3": "adjusted_gross_income",
            "L5": "taxable_income",
            "L13": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "MI_1040",
        "input_map": {},
        "fed_import_map": {"L11": "L10"},
        "output_map": {
            "L14": "adjusted_gross_income",
            "L16": "taxable_income",
            "L17": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "OR_40",
        "input_map": {
            "filing_status": _oregon_regular_spouse_box,
            "num_dependents": "L6c",
            "filer_65_or_older": _oregon_filer_65_box,
            "spouse_65_or_older": _oregon_spouse_65_box,
        },
        "output_map": {
            "L7": "adjusted_gross_income",
            "L19": "taxable_income",
            "L31": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "AZ_140",
        "input_map": {},
        "output_map": {
            "L42": "adjusted_gross_income",
            "L45": "taxable_income",
            "L52": "total_tax",
        },
    },
    # 2025
    {
        "year": 2025,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1a",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            # Form 1040 lines 2a, 4a-6a and Schedule 1 line 7; OTS computes line 6b
            # and reads line 2a only in its Social Security Benefits Worksheet.
            "tax_exempt_interest": "L2a",
            "social_security_benefits": "L6a",
            "ira_distributions": "L4a",
            "taxable_ira_distributions": _absent_as_zero("L4b"),
            "pensions": "L5a",
            "taxable_pensions": _absent_as_zero("L5b"),
            "unemployment_compensation": "S1_7",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            # Schedule A line 5d is reached through line 5a; OTS sums 5a-5c and
            # runs the State and Local Tax Deduction Worksheet on the sum.
            "schedule_a_state_and_local_taxes": "A5a",
            # Schedule 1-A (OTS reads it when the return carries S1A_2a, which
            # the template always does): line 4a W-2 box 7 tips, line 14a
            # W-2 box 1 overtime, and line 22 column (iii) for one vehicle,
            # which line 23 totals. The senior deduction (Part V) comes from
            # the age-65 boxes.
            "qualified_tips": "S1A_4a",
            "qualified_overtime": "S1A_14a",
            "vehicle_loan_interest": "S1A_22aiii",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            # OTS 2025 output uses L11a/L11b; L11b is AGI after adjustments.
            "L11b": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2025,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L13": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
            "self_employment_income": "L6a",
            "rental_income": "L7",
            "ma_interest_and_dividends": "L20",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2025,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "NC_D400",
        "input_map": {
            "filing_status": "Status",
        },
        "output_map": {
            "L6": "adjusted_gross_income",
            "L14": "taxable_income",
            "L15": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "NJ_1040",
        "input_map": {
            "filing_status": "Status",
            "w2_income": "L15",
            "taxable_interest": "L16a",
            "ordinary_dividends": "L17",
            "self_employment_income": "L18",
            "short_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "long_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "schedule_8812_qualifying_children": "L10",
            "schedule_8812_other_dependents": "L11",
            "filer_65_or_older": _nj_filer_65_box,
            "spouse_65_or_older": _nj_spouse_65_box,
            "rental_income": _nj_rental_income,
        },
        "output_map": {
            "L29": "adjusted_gross_income",
            "L39": "taxable_income",
            "L54": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "PA_40",
        "input_map": {
            "filing_status": _pa_filing_status,
            "w2_income": "L1a",
            "taxable_interest": "L2",
            "ordinary_dividends": "L3",
            "self_employment_income": "L4",
            "short_term_capital_gains": _PA_PROPERTY_GAINS,
            "long_term_capital_gains": _PA_PROPERTY_GAINS,
            "rental_income": "L6",
        },
        "output_map": {
            "L9": "adjusted_gross_income",
            "L11": "taxable_income",
            "L12": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "VA_760",
        "input_map": {"filing_status": _va_filing_status},
        "fed_import_map": {"L11b": "L1"},
        "output_map": {
            "L9": "adjusted_gross_income",
            "L15": "taxable_income",
            "L18": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "OH_IT1040",
        "input_map": {"oh_exemption_count": "Exemptions"},
        "fed_import_map": {"L11b": "L1"},
        "output_map": {
            "L3": "adjusted_gross_income",
            "L5": "taxable_income",
            "L13": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "MI_1040",
        "input_map": {},
        "fed_import_map": {"L11b": "L10"},
        "output_map": {
            "L14": "adjusted_gross_income",
            "L16": "taxable_income",
            "L17": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "OR_40",
        "input_map": {
            "filing_status": _oregon_regular_spouse_box,
            "num_dependents": "L6c",
            "filer_65_or_older": _oregon_filer_65_box,
            "spouse_65_or_older": _oregon_spouse_65_box,
        },
        "output_map": {
            "L7": "adjusted_gross_income",
            "L19": "taxable_income",
            "L31": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "AZ_140",
        "input_map": {},
        "output_map": {
            "L42": "adjusted_gross_income",
            "L45": "taxable_income",
            "L52": "total_tax",
        },
    },
    # 2023
    {
        "year": 2023,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1a",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            "L11": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2023,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L15": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2023,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2023,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    {
        "year": 2023,
        "form_id": "NC_D400",
        "input_map": {
            "filing_status": "Status",
        },
        "output_map": {
            "L6": "adjusted_gross_income",
            "L14": "taxable_income",
            "L15": "total_tax",
        },
    },
    {
        "year": 2023,
        "form_id": "NJ_1040",
        "input_map": {
            "filing_status": "Status",
            "w2_income": "L15",
            "taxable_interest": "L16a",
            "ordinary_dividends": "L17",
            "self_employment_income": "L18",
            "short_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "long_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "schedule_8812_qualifying_children": "L10",
            "schedule_8812_other_dependents": "L11",
            "filer_65_or_older": _nj_filer_65_box,
            "spouse_65_or_older": _nj_spouse_65_box,
            "rental_income": _nj_rental_income,
        },
        "output_map": {
            "L29": "adjusted_gross_income",
            "L39": "taxable_income",
            "L54": "total_tax",
        },
    },
    {
        "year": 2023,
        "form_id": "PA_40",
        "input_map": {
            "filing_status": _pa_filing_status,
            "w2_income": "L1a",
            "taxable_interest": "L2",
            "ordinary_dividends": "L3",
            "self_employment_income": "L4",
            "short_term_capital_gains": _PA_PROPERTY_GAINS,
            "long_term_capital_gains": _PA_PROPERTY_GAINS,
            "rental_income": "L6",
        },
        "output_map": {
            "L9": "adjusted_gross_income",
            "L11": "taxable_income",
            "L12": "total_tax",
        },
    },
    {
        "year": 2023,
        "form_id": "VA_760",
        "input_map": {"filing_status": _va_filing_status},
        "fed_import_map": {"L11": "L1"},
        "output_map": {
            "L9": "adjusted_gross_income",
            "L15": "taxable_income",
            "L18": "total_tax",
        },
    },
    {
        "year": 2023,
        "form_id": "OH_IT1040",
        "input_map": {},
        "fed_import_map": {"L11": "L1"},
        "output_map": {
            "L3": "adjusted_gross_income",
            "L5": "taxable_income",
            "L13": "total_tax",
        },
    },
    # 2022
    {
        "year": 2022,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1a",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            "L11": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2022,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L15": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2022,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2022,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    # 2021
    {
        "year": 2021,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            "L11": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2021,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L15": "adjusted_gross_income",
            "L19": "taxable_income",
            "L65": "total_tax",
        },
    },
    {
        "year": 2021,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2021,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    # 2020
    {
        "year": 2020,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains_pre2021, "short", 2020),
            "long_term_capital_gains": partial(capital_gains_pre2021, "long", 2020),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8",  # This assumes 'schedule_1_income' consolidates all other income reported in Schedule 1
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            "L11": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2020,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L15": "adjusted_gross_income",
            "L19": "taxable_income",
            "L65": "total_tax",
        },
    },
    {
        "year": 2020,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2020,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    # 2019
    {
        "year": 2019,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains_pre2021, "short", 2019),
            "long_term_capital_gains": partial(capital_gains_pre2021, "long", 2019),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8",  # Assumes 'schedule_1_income' consolidates all Schedule 1 income types
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
        },
        "output_map": {
            "L8b": "adjusted_gross_income",
            "L11": "taxable_income",
            "L16": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2019,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L15": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2019,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2019,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    # 2018
    {
        "year": 2018,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1",  # Wages, salaries, tips
            "taxable_interest": "L2b",  # Taxable Interest
            "qualified_dividends": "L3a",  # Qualified Dividends
            "ordinary_dividends": "L3b",  # Ordinary Dividends
            "short_term_capital_gains": partial(capital_gains_pre2021, "short", 2018),
            "long_term_capital_gains": partial(capital_gains_pre2021, "long", 2018),
            "self_employment_income": "S1_12",
            "rental_income": "S1_17",
            "schedule_1_income": "S1_21",  # Assuming 'Other income' covers Schedule 1 income types
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "incentive_stock_option_gains": "AMTws3",  # Other adjustments under AMT
            "collectibles_gain": "Collectibles",
        },
        "output_map": {
            "L7": "adjusted_gross_income",
            "L10": "taxable_income",
            "L15": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2018,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L15": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2018,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2018,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
]


NATURAL_FORM_CONFIG = dict(
    ((form.year, form.form_id), form)
    for form in (NaturalFormMapping(**e) for e in _NATURAL_FORM_CONFIG)
)


def _se_income_to_8959_l8(se_income):
    # Schedule SE line 4c stops below $400, so line 6 (Form 8959 line 8) is zero.
    se_earnings = se_income * 0.9235
    return ("L8", str(round(se_earnings)) if se_earnings >= 400 else "0")


_SUBORDINATE_FORM_CONFIG = [
    # 2023 Schedule 8812 — Phase 2 (needs AGI and tax from a preliminary
    # 1040). See the 2024 entry.
    {
        "year": 2023,
        "form_id": "Form_8812",
        "phase": 2,
        "input_map": {
            "schedule_8812_qualifying_children": "L4",
            "schedule_8812_other_dependents": "L6",
            "filing_status": "Status",
        },
        "fed_import_map": {"L11": "L1", "L18": "L13"},
        "export_map": {"L14": "L19"},
        "output_map": {"L14": "child_tax_credit"},
    },
    # 2024 Schedule SE — Phase 1 (no federal dependency)
    {
        "year": 2024,
        "form_id": "US_1040_Sched_SE",
        "phase": 1,
        "input_map": {
            "self_employment_income": "L2",
            # Line 8a: the filer's own social security wages, which fill the wage base
            # before self-employment earnings do. See TaxReturnInput.schedule_se_ss_wages.
            "schedule_se_ss_wages": "L8a",
        },
        "export_map": {"L12": "S2_4", "L13": "S1_15"},
        "output_map": {"L12": "se_tax"},
    },
    # 2024 Form 8959 — Phase 1 (no federal dependency)
    {
        "year": 2024,
        "form_id": "Form_8959",
        "phase": 1,
        "input_map": {
            "w2_income": "L1",
            "filing_status": "Status",
            "self_employment_income": _se_income_to_8959_l8,
        },
        "export_map": {"L18": "S2_11"},
        "output_map": {"L18": "additional_medicare_tax"},
    },
    # 2024 Form 8995/8995-A — Phase 2 (preliminary 1040 feeds the deduction
    # back into the final 1040). OTS supplies the independent simplified-form
    # components; Python orchestration applies the missing 8995-A limitation.
    {
        "year": 2024,
        "form_id": "Form_8995",
        "phase": 2,
        "input_map": {},
        "export_map": {"L15": "L13"},
        "activation_naturals": [
            "self_employment_income",
            "qbi_w2_wages",
            "qbi_ubia",
            "qbi_is_sstb",
        ],
        "output_map": {"L15": "qbi_deduction"},
    },
    # 2024 Schedule 8812 — Phase 2, after Form 8995 so the credit limit sees
    # the QBI deduction. Line 13 is Credit Limit Worksheet A, which
    # is Form 1040 line 18 less Schedule 3 credits no tenforty input reaches,
    # so it is line 18. Line 4 takes the CTC children, line 6 the other
    # dependents (both counts derived from num_dependents and
    # num_ctc_dependents). Line 14 is the nonrefundable credit, Form 1040 line 19; the refundable ACTC (line
    # 27, Form 1040 line 28) is a payment and does not change line 24.
    {
        "year": 2024,
        "form_id": "Form_8812",
        "phase": 2,
        "input_map": {
            "schedule_8812_qualifying_children": "L4",
            "schedule_8812_other_dependents": "L6",
            "filing_status": "Status",
        },
        "fed_import_map": {"L11": "L1", "L18": "L13"},
        "export_map": {"L14": "L19"},
        "output_map": {"L14": "child_tax_credit"},
    },
    # 2024 Form 8960 — Phase 3 (needs AGI from 1040)
    {
        "year": 2024,
        "form_id": "Form_8960",
        "phase": 3,
        "input_map": {
            "taxable_interest": "L1",
            "ordinary_dividends": "L2",
            "rental_income": "L4a",
            "filing_status": "Status",
        },
        # L5a is "net gain from disposition of property" — Form 8960 takes it
        # from Form 1040 line 7, which is the Schedule D result with the
        # section 1211(b) $3,000 loss limitation already applied and both
        # holding periods already netted. Importing it is what the form
        # instructs; reconstructing it from the gain naturals would drop the
        # limitation and have to re-net the two terms by hand.
        #
        # Line 5a intentionally carries ALL of line 7. Gain from property held
        # in an active trade or business is excluded from net investment income
        # on line 5b, not by filtering 5a. We map no 5b because no input can
        # produce business-property gain; add both together if one ever does.
        "fed_import_map": {"L11": "L13", "L7": "L5a"},
        "activation_naturals": [
            "short_term_capital_gains",
            "long_term_capital_gains",
        ],
        "output_map": {"L17": "niit"},
        "total_tax_key": "L17",
        "defaults": {
            "Entity": "Individual",
            "Sec6013g": "No",
            "Sec6013h": "No",
            "Sec1141_10g": "No",
        },
    },
    # 2025 Schedule SE — Phase 1
    {
        "year": 2025,
        "form_id": "US_1040_Sched_SE",
        "phase": 1,
        "input_map": {
            "self_employment_income": "L2",
            # Line 8a: the filer's own social security wages, which fill the wage base
            # before self-employment earnings do. See TaxReturnInput.schedule_se_ss_wages.
            "schedule_se_ss_wages": "L8a",
        },
        "export_map": {"L12": "S2_4", "L13": "S1_15"},
        "output_map": {"L12": "se_tax"},
    },
    # 2025 Form 8959 — Phase 1
    {
        "year": 2025,
        "form_id": "Form_8959",
        "phase": 1,
        "input_map": {
            "w2_income": "L1",
            "filing_status": "Status",
            "self_employment_income": _se_income_to_8959_l8,
        },
        "export_map": {"L18": "S2_11"},
        "output_map": {"L18": "additional_medicare_tax"},
    },
    # 2025 Form 8995/8995-A — Phase 2; see the 2024 entry above.
    {
        "year": 2025,
        "form_id": "Form_8995",
        "phase": 2,
        "input_map": {},
        "export_map": {"L15": "L13a"},
        "activation_naturals": [
            "self_employment_income",
            "qbi_w2_wages",
            "qbi_ubia",
            "qbi_is_sstb",
        ],
        "output_map": {"L15": "qbi_deduction"},
    },
    # 2025 Schedule 8812 — Phase 2, after Form 8995 so the credit limit sees
    # the QBI deduction. See the 2024 entry; AGI is L11b from 2025.
    {
        "year": 2025,
        "form_id": "Form_8812",
        "phase": 2,
        "input_map": {
            "schedule_8812_qualifying_children": "L4",
            "schedule_8812_other_dependents": "L6",
            "filing_status": "Status",
        },
        "fed_import_map": {"L11b": "L1", "L18": "L13"},
        "export_map": {"L14": "L19"},
        "output_map": {"L14": "child_tax_credit"},
    },
    # 2025 Form 8960 — Phase 3
    {
        "year": 2025,
        "form_id": "Form_8960",
        "phase": 3,
        "input_map": {
            "taxable_interest": "L1",
            "ordinary_dividends": "L2",
            "rental_income": "L4a",
            "filing_status": "Status",
        },
        # See the 2024 Form 8960 entry for why line 5a is imported from the
        # 1040 rather than mapped from the gain naturals. The 2025 1040 splits
        # the capital-gain line, so the gain is on L7a here, not L7 — the same
        # year shift as L11 -> L11b for AGI.
        "fed_import_map": {"L11b": "L13", "L7a": "L5a"},
        "activation_naturals": [
            "short_term_capital_gains",
            "long_term_capital_gains",
        ],
        "output_map": {"L17": "niit"},
        "total_tax_key": "L17",
        "defaults": {
            "Entity": "Individual",
            "Sec6013g": "No",
            "Sec6013h": "No",
            "Sec1141_10g": "No",
        },
    },
]


def _build_subordinate_config() -> dict[int, list[SubordinateFormConfig]]:
    configs = [SubordinateFormConfig(**e) for e in _SUBORDINATE_FORM_CONFIG]
    result: dict[int, list[SubordinateFormConfig]] = {}
    for cfg in configs:
        result.setdefault(cfg.year, []).append(cfg)
    for year in result:
        result[year].sort(key=lambda c: c.phase)
    return result


SUBORDINATE_FORM_CONFIG = _build_subordinate_config()


METADATA_OUTPUT_FIELDS: tuple[str, ...] = ("assumptions",)
"""InterpretedTaxReturn fields that describe the computation rather than report a
number; None on a failed return."""

NUMERIC_OUTPUT_FIELDS: tuple[str, ...] = (
    "total_tax",
    "federal_adjusted_gross_income",
    "federal_effective_tax_rate",
    "federal_tax_bracket",
    "federal_taxable_income",
    "federal_qbi_deduction",
    "federal_amt",
    "federal_income_tax",
    "federal_se_tax",
    "federal_niit",
    "federal_additional_medicare_tax",
    "federal_child_tax_credit",
    "federal_earned_income_credit",
    "federal_total_tax",
    "state_adjusted_gross_income",
    "state_taxable_income",
    "state_total_tax",
    "state_tax_bracket",
    "state_effective_tax_rate",
)
"""The numeric outputs, NaN on a failed return. Written out, not derived, so a
field added to InterpretedTaxReturn must be classified (state_facts_test)."""
