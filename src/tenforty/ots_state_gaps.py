"""State inputs tenforty's OTS maps do not deliver, refused rather than dropped.

The federal 1040 reads each of these inputs, but the state program never
receives it: tenforty's natural map for that state form has no entry for it,
and the program does not read the federal return for it. OTS would compute the
state tax as if the input were zero, although the state form uses it on the
line named in ``form_line``. A nonzero value is therefore refused before any
engine runs; zero passes.

``qualified_dividends`` needs no entry of its own: ``ordinary_dividends``
includes it, and is raised to it when smaller, so a return with qualified
dividends always gives ``ordinary_dividends`` the nonzero value refused.

Only inputs the state's law uses are listed. An input a state legitimately
ignores (Pennsylvania has no itemized deductions; North Carolina no age
exemption) is not a gap and is never refused.

The table is hand-kept data. tests/ots_state_gaps_test.py checks each entry
still drops its input on OTS, so an entry whose map is fixed fails there until
it is removed. The map fixes are tracked by the bead each entry names.
"""

from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass
from typing import Any

from .models import STATE_TO_FORM, OTSDeductionType, OTSState, UnsupportedInputError

ITEMIZING_INPUTS = ("federal_itemized", "itemized_deductions", "state_and_local_taxes")


@dataclass(frozen=True)
class StateInputGap:
    """One input a state form uses that tenforty's OTS map does not deliver."""

    form_id: str
    years: frozenset[int]
    name: str
    form_line: str
    bead: str
    applies: Callable[[dict[str, Any]], bool] | None = None
    remedy: str = ""

    def refuses(self, natural_form_values: dict[str, Any]) -> bool:
        """Whether this return gives the input a value the state program drops."""
        if not _nonzero(natural_form_values.get(self.name)):
            return False
        return self.applies is None or self.applies(natural_form_values)


def _nonzero(value: object) -> bool:
    if isinstance(value, dict):
        return bool(value.get("regular_tax"))
    return bool(value)


def _not_forced_standard(natural_form_values: dict[str, Any]) -> bool:
    return natural_form_values.get("standard_or_itemized") != OTSDeductionType.STANDARD


_STANDARD_REMEDY = (
    " If the return takes the standard deduction, pass "
    "standard_or_itemized='Standard', and the state computes with its "
    "standard deduction."
)


def _gaps(
    form_id: str,
    years: range | tuple[int, ...],
    bead: str,
    lines: dict[str, str],
    *,
    applies: Callable[[dict[str, Any]], bool] | None = None,
    remedy: str = "",
) -> list[StateInputGap]:
    return [
        StateInputGap(form_id, frozenset(years), name, line, bead, applies, remedy)
        for name, line in lines.items()
    ]


def _itemizing(form_id: str, years: range, bead: str, line: str) -> list[StateInputGap]:
    return _gaps(
        form_id,
        years,
        bead,
        dict.fromkeys(ITEMIZING_INPUTS, line),
        applies=_not_forced_standard,
        remedy=_STANDARD_REMEDY,
    )


def _has_ctc_children(natural_form_values: dict[str, Any]) -> bool:
    ctc_children = natural_form_values.get("num_ctc_dependents")
    if ctc_children is None:
        ctc_children = natural_form_values.get("num_dependents")
    return bool(ctc_children)


_NC_CHILDREN_REMEDY = (
    " Earlier releases computed this return on OTS with no line 10b child "
    "deduction (up to $3,000 per child, by filing status and federal AGI), so "
    "North Carolina tax was overstated by the flat rate on it (up to $142.50 "
    "per child for 2023). If no dependent is a qualifying child for the "
    "federal child tax credit, pass num_ctc_dependents=0. For 2024 and 2025, "
    "backend='auto' or 'graph' computes the child deduction; for 2023 there "
    "is no graph North Carolina return, so compute the child deduction "
    "outside tenforty."
)


_MA_OTS_TEMPLATE = "(label from the OTS 2024 and 2025 MA_1 templates)"
_MA_AGE = f"MA Form 1 line 2, the age 65 or over exemption {_MA_OTS_TEMPLATE}"
_MA_UNMAPPED_YEARS = range(2018, 2024)
_MA_GAINS_REMEDY = (
    " OTS MA_1 has no Schedule D: Massachusetts gains need the Schedule B and D "
    "amounts and the No Tax Status test on them, which OTS does not compute "
    "(its worksheet takes line 20 but no gain). Tracked in tenforty-r91.14."
)

OTS_STATE_INPUT_GAPS: tuple[StateInputGap, ...] = (
    *_gaps(
        "MA_1",
        _MA_UNMAPPED_YEARS,
        "tenforty-r91.14",
        {
            "taxable_interest": "MA Form 1 line 20, interest and dividends from "
            f"Schedule B {_MA_OTS_TEMPLATE}",
            "ordinary_dividends": "MA Form 1 line 20, interest and dividends from "
            f"Schedule B {_MA_OTS_TEMPLATE}",
        },
    ),
    *_gaps(
        "MA_1",
        range(2018, 2026),
        "tenforty-r91.14",
        {
            "short_term_capital_gains": "MA Form 1 line 23a, 8.5% income from "
            f"Schedule B {_MA_OTS_TEMPLATE}",
            "long_term_capital_gains": "MA Form 1 line 24, long-term capital gains "
            f"from Schedule D {_MA_OTS_TEMPLATE}",
        },
        remedy=_MA_GAINS_REMEDY,
    ),
    *_gaps(
        "MA_1",
        range(2018, 2026),
        "tenforty-r91.14",
        {
            "filer_65_or_older": _MA_AGE,
            "spouse_65_or_older": _MA_AGE,
        },
    ),
    *_gaps(
        "MA_1",
        range(2019, 2024),
        "tenforty-r91.14",
        {
            "self_employment_income": "MA Form 1 line 6a, business income from "
            f"Schedule C {_MA_OTS_TEMPLATE}",
            "rental_income": "MA Form 1 line 7, rental, royalty and REMIC income "
            f"{_MA_OTS_TEMPLATE}",
        },
    ),
    *_gaps(
        "VA_760",
        range(2023, 2026),
        "tenforty-r91.16",
        dict.fromkeys(
            ("filer_65_or_older", "spouse_65_or_older"),
            "Form 760 line 12, the $800 exemption per 65-or-over box, and line 4, "
            "the age deduction",
        ),
    ),
    *_itemizing(
        "VA_760",
        range(2023, 2026),
        "tenforty-r91.16",
        "Form 760 line 10, itemized deductions, which Virginia requires when the "
        "federal return itemizes",
    ),
    *_gaps(
        "VA_760",
        range(2023, 2026),
        "tenforty-r91.22",
        {
            "num_dependents": "Form 760 line 12, the $930 exemption per dependent",
        },
    ),
    *_itemizing(
        "NC_D400",
        range(2023, 2026),
        "tenforty-r91.17",
        "D-400 line 11, N.C. itemized deductions (Form D-400 Schedule A)",
    ),
    *_gaps(
        "NC_D400",
        range(2023, 2026),
        "tenforty-r91.12",
        {
            "num_dependents": "D-400 line 10a, qualifying children for the "
            "line 10b child deduction (up to $3,000 each)",
        },
        applies=_has_ctc_children,
        remedy=_NC_CHILDREN_REMEDY,
    ),
    *_gaps(
        "OR_40",
        (2025,),
        "tenforty-s48h.119",
        {
            "qualified_tips": "Schedule OR-ASC subtraction code 390, the "
            "federal tips deduction, in OR-40 line 13",
            "qualified_overtime": "Schedule OR-ASC subtraction code 391, the "
            "federal overtime deduction, in OR-40 line 13",
            "vehicle_loan_interest": "Schedule OR-ASC subtraction code 392, the "
            "federal car loan interest deduction, in OR-40 line 13",
        },
        remedy=" backend='auto' or 'graph' computes it.",
    ),
    *_gaps(
        "AZ_140",
        range(2024, 2026),
        "tenforty-s48h.51",
        {
            "num_dependents": "AZ Form 140 lines 10a and 10b, dependents, for the "
            "dependent tax credit (label from the OTS AZ_140 template)",
            "filer_65_or_older": "AZ Form 140 line 8, filers age 65 or over, for "
            "the age exemption (label from the OTS AZ_140 template)",
            "spouse_65_or_older": "AZ Form 140 line 8, filers age 65 or over, for "
            "the age exemption (label from the OTS AZ_140 template)",
        },
    ),
)


@dataclass(frozen=True)
class StateDomainLimit:
    """A mapped input whose value OTS prices wrongly in part of its domain."""

    form_id: str
    years: frozenset[int]
    name: str
    reason: str
    bead: str
    applies: Callable[[dict[str, Any]], bool]

    def refuses(self, natural_form_values: dict[str, Any]) -> bool:
        """Whether this return puts the input where OTS does not compute it."""
        return _nonzero(natural_form_values.get(self.name)) and self.applies(
            natural_form_values
        )


_MA_INTEREST_AND_DIVIDENDS = ("taxable_interest", "ordinary_dividends")
_MA_PERSONAL_EXEMPTION = {
    "Single": 4_400.0,
    "Married/Sep": 4_400.0,
    "Head_of_House": 6_800.0,
    "Married/Joint": 8_800.0,
}
# Statutory 4% surtax thresholds (2024 and 2025 Form 1 instructions).
_MA_SURTAX_THRESHOLD = {2024: 1_053_750.0, 2025: 1_083_150.0}
# Schedule B line 36 moves excess exemptions onto interest and dividends for
# these statuses only; Married/Sep cannot transfer them.
_MA_EXEMPTION_TRANSFER_STATUSES = frozenset(
    {"Single", "Head_of_House", "Married/Joint"}
)


def _ma_ordinary_income(values: dict[str, Any]) -> float:
    return sum(
        float(values.get(name) or 0.0)
        for name in ("w2_income", "self_employment_income", "rental_income")
    )


def _ma_exemptions(values: dict[str, Any]) -> float:
    return _MA_PERSONAL_EXEMPTION.get(
        str(values.get("filing_status")), 0.0
    ) + 1_000.0 * int(values.get("num_dependents") or 0)


def _ma_income_past_the_surtax(values: dict[str, Any], threshold: float) -> bool:
    """Whether Form 1 line 19 plus Schedule B interest and dividends pass the surtax."""
    line_19 = max(
        0.0,
        _ma_ordinary_income(values)
        - float(values.get("ma_contribution_deduction") or 0.0)
        - _ma_exemptions(values),
    )
    interest_and_dividends = sum(
        float(values.get(name) or 0.0) for name in _MA_INTEREST_AND_DIVIDENDS
    )
    return line_19 + interest_and_dividends > threshold


def _ma_exemptions_exceed_ordinary_income(values: dict[str, Any]) -> bool:
    if str(values.get("filing_status")) not in _MA_EXEMPTION_TRANSFER_STATUSES:
        return False
    deduction = float(values.get("ma_contribution_deduction") or 0.0)
    return _ma_ordinary_income(values) - deduction < _ma_exemptions(values)


_MA_SURTAX_REASON = (
    "OTS MA_1 measures the 4% surtax on Form 1 line 19 alone, leaving out "
    "Schedule B interest and dividends, so it would under-tax a return whose "
    "line 19 plus Schedule B income passes the surtax threshold"
)
_MA_EXCESS_EXEMPTION_REASON = (
    "OTS MA_1 does not apply excess personal exemptions against Schedule B "
    "interest and dividends (Schedule B line 36), so it would over-tax a "
    "Single, Head of Household or joint return whose exemptions exceed its other "
    "income"
)

OTS_STATE_DOMAIN_LIMITS: tuple[StateDomainLimit, ...] = (
    *(
        StateDomainLimit(
            "MA_1",
            frozenset({year}),
            name,
            _MA_SURTAX_REASON,
            "tenforty-r91.14",
            lambda values, threshold=threshold: _ma_income_past_the_surtax(
                values, threshold
            ),
        )
        for year, threshold in _MA_SURTAX_THRESHOLD.items()
        for name in _MA_INTEREST_AND_DIVIDENDS
    ),
    *(
        StateDomainLimit(
            "MA_1",
            frozenset(_MA_SURTAX_THRESHOLD),
            name,
            _MA_EXCESS_EXEMPTION_REASON,
            "tenforty-r91.14",
            _ma_exemptions_exceed_ordinary_income,
        )
        for name in _MA_INTEREST_AND_DIVIDENDS
    ),
)


def ots_state_input_gap(
    name: str, year: int, state: OTSState | str | None
) -> StateInputGap | None:
    """Return the gap that refuses a nonzero ``name`` on this OTS return, if any."""
    if state is None or state == "":
        return None
    form_id = STATE_TO_FORM.get(OTSState(state))
    return next(
        (
            gap
            for gap in OTS_STATE_INPUT_GAPS
            if gap.form_id == form_id and year in gap.years and gap.name == name
        ),
        None,
    )


def require_ots_state_inputs(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    """Refuse a nonzero input the state uses that the OTS map does not deliver."""
    form_id = STATE_TO_FORM.get(state)
    for gap in OTS_STATE_INPUT_GAPS:
        if gap.form_id != form_id or year not in gap.years:
            continue
        if not gap.refuses(natural_form_values):
            continue
        value = natural_form_values.get(gap.name)
        raise UnsupportedInputError(
            f"{gap.name}={value!r} is not yet mapped for {state.value} on OTS "
            f"({form_id} {year}). The state form uses it ({gap.form_line}), but "
            f"tenforty does not pass it to the {state.value} program, which would "
            f"compute the state tax without it. Tracked in {gap.bead}.{gap.remedy}"
        )
    for limit in OTS_STATE_DOMAIN_LIMITS:
        if limit.form_id != form_id or year not in limit.years:
            continue
        if limit.refuses(natural_form_values):
            raise UnsupportedInputError(
                f"{limit.name}={natural_form_values.get(limit.name)!r} is outside "
                f"what OTS computes for {state.value} ({form_id} {year}): "
                f"{limit.reason}. Tracked in {limit.bead}."
            )
