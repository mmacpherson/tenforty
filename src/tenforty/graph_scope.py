"""Which state returns ``backend="auto"`` may compute on the graph backend.

A state's return enters graph scope only once its known graph-side defects are
closed, official-value fixtures support it (tenforty-du9, approved 2026-11-03),
and no policy decision holds it out. Scope is inferred down, never up: a (state, year) is in scope only
by an explicit entry in ``IN_SCOPE``, and every other graph return is excluded
for the reasons ``exclusion_reasons`` gives. ``backend="graph"`` refuses an
excluded return too, unless the caller passes ``allow_unvalidated=True``.

The tables below are hand-kept data. tests/graph_scope_test.py checks them
against the known-defect signatures in tests/ and the fixture documents in
docs/validation/state-fixtures, in both directions.
"""

from __future__ import annotations

from .models import OTSState

S = OTSState

GRAPH_SCOPE_YEARS: tuple[int, ...] = (2024, 2025)

EVIDENCE = "evidence: tenforty-b72.12"
"""No official-value fixture supports this return yet."""

NO_INCOME_TAX_STATES: frozenset[OTSState] = frozenset(
    {S.AK, S.FL, S.NV, S.SD, S.TN, S.TX, S.WA, S.WY}
)

IN_SCOPE: frozenset[tuple[OTSState, int]] = frozenset(
    {
        (S.MS, 2024),
        (S.OR, 2024),
        (S.OR, 2025),
        (S.IL, 2024),
        (S.IL, 2025),
    }
    | {(state, year) for state in NO_INCOME_TAX_STATES for year in GRAPH_SCOPE_YEARS}
    | {(state, year) for state in (S.ME, S.NC) for year in GRAPH_SCOPE_YEARS}
)

OFFICIAL_FIXTURES: frozenset[tuple[OTSState, int]] = frozenset(
    {
        (S.CA, 2024),
        (S.LA, 2024),
        (S.OR, 2024),
        (S.OR, 2025),
        (S.IL, 2024),
        (S.IL, 2025),
        (S.NC, 2024),
        (S.NC, 2025),
    }
    | {
        (state, year)
        for state in (
            S.CO,
            S.GA,
            S.HI,
            S.IL,
            S.IN,
            S.KS,
            S.MA,
            S.MD,
            S.ME,
            S.MO,
            S.MS,
            S.NC,
            S.NJ,
            S.OH,
            S.VA,
        )
        for year in GRAPH_SCOPE_YEARS
    }
    | {(state, year) for state in (S.VT, S.WI) for year in GRAPH_SCOPE_YEARS}
    | {
        (state, year)
        for state in (
            S.AL,
            S.AR,
            S.AZ,
            S.CA,
            S.CT,
            S.DC,
            S.DE,
            S.IA,
            S.ID,
            S.KY,
            S.MI,
            S.MN,
            S.MT,
            S.ND,
            S.NE,
            S.NM,
            S.NY,
            S.OK,
            S.PA,
            S.RI,
            S.SC,
            S.UT,
            S.WV,
        )
        for year in GRAPH_SCOPE_YEARS
    }
)
"""Returns with a docs/validation/state-fixtures document of official values."""


def _both_years(*beads: str) -> dict[int, tuple[str, ...]]:
    return dict.fromkeys(GRAPH_SCOPE_YEARS, beads)


# tenforty-nuc6 denotes the remaining states whose graph forms feed the
# deprecated itemized_deductions (and, for now, federal_itemized.regular_tax)
# straight into their own itemized lines.
_DEFECTS_BY_STATE: dict[OTSState, dict[int, tuple[str, ...]]] = {
    S.AL: _both_years("tenforty-nuc6", "tenforty-s48h.47", "tenforty-yu51"),
    S.AR: {
        2024: (
            "tenforty-b72.57",
            "tenforty-b72.58",
            "tenforty-b72.59",
            "tenforty-b72.87",
            "tenforty-nuc6",
            "tenforty-tj2.20",
        ),
        2025: (
            "tenforty-b72.56",
            "tenforty-b72.57",
            "tenforty-b72.58",
            "tenforty-b72.59",
            "tenforty-b72.87",
            "tenforty-nuc6",
            "tenforty-tj2.20",
        ),
    },
    S.AZ: {
        2024: (
            "tenforty-b72.60",
            "tenforty-b72.61",
            "tenforty-nuc6",
        ),
        2025: (
            "tenforty-b72.42",
            "tenforty-b72.61",
            "tenforty-nuc6",
        ),
    },
    S.CA: _both_years(
        "tenforty-b72.42",
        "tenforty-b72.54",
        "tenforty-nuc6",
        "tenforty-s48h.44",
        "tenforty-tj2.20",
        "tenforty-yu51",
    ),
    S.CO: _both_years("tenforty-b72.42", "tenforty-b72.51", "tenforty-tj2.20"),
    S.CT: _both_years("tenforty-b72.62"),
    S.DC: {
        2024: (
            "tenforty-b72.64",
            "tenforty-s48h.73",
            "tenforty-tj2.20",
        ),
        2025: (
            "tenforty-b72.63",
            "tenforty-b72.64",
            "tenforty-s48h.73",
        ),
    },
    S.DE: _both_years("tenforty-nuc6", "tenforty-s48h.52"),
    S.GA: _both_years("tenforty-b72.42", "tenforty-nuc6"),
    S.HI: _both_years("tenforty-b72.41", "tenforty-nuc6", "tenforty-tj2.20"),
    S.IA: _both_years("tenforty-b72.65", "tenforty-b72.66"),
    S.ID: {
        2024: (
            "tenforty-b72.42",
            "tenforty-s48h.53",
        ),
        2025: (
            "tenforty-b72.42",
            "tenforty-b72.67",
            "tenforty-s48h.53",
        ),
    },
    S.IN: _both_years("tenforty-b72.42"),
    S.KS: _both_years("tenforty-b72.42", "tenforty-nuc6", "tenforty-tj2.20"),
    S.KY: _both_years("tenforty-b72.42", "tenforty-b72.68", "tenforty-b72.69"),
    S.LA: {2024: ("tenforty-tj2.20",)},
    S.MA: _both_years("tenforty-b72.40"),
    S.MD: {2024: ("tenforty-scvq",), 2025: ("tenforty-jusn", "tenforty-scvq")},
    S.MI: _both_years("tenforty-s48h.45"),
    S.MN: _both_years(
        "tenforty-b72.42",
        "tenforty-b72.70",
        "tenforty-b72.71",
        "tenforty-nuc6",
        "tenforty-s48h.59",
        "tenforty-tj2.20",
    ),
    # MS 2025 line 17 rounds the binary product 4.4% x balance, so some exact
    # half-dollar ties enter $1 low; re-admit when the strict xfail flips.
    S.MS: {2025: ("tenforty-s48h.77",)},
    S.MO: _both_years("tenforty-b72.46", "tenforty-nuc6"),
    S.MT: _both_years("tenforty-b72.7", "tenforty-b72.42", "tenforty-b72.72"),
    S.ND: _both_years(
        "tenforty-b72.42", "tenforty-b72.73", "tenforty-b72.74", "tenforty-tj2.20"
    ),
    S.NE: _both_years("tenforty-b72.42", "tenforty-b72.75", "tenforty-b72.76"),
    S.NJ: _both_years("tenforty-b72.38", "tenforty-tj2.20"),
    S.NM: _both_years("tenforty-b72.77", "tenforty-s48h.62", "tenforty-tj2.20"),
    S.NY: _both_years(
        "tenforty-b72.4",
        "tenforty-b72.42",
        "tenforty-b72.49",
        "tenforty-nuc6",
        "tenforty-tj2.20",
    ),
    S.OK: _both_years("tenforty-b72.78", "tenforty-b72.79"),
    S.PA: _both_years("tenforty-b72.42", "tenforty-s48h.46"),
    S.RI: _both_years("tenforty-b72.85", "tenforty-b72.86"),
    S.SC: {
        2024: (
            "tenforty-b72.80",
            "tenforty-b72.82",
            "tenforty-s48h.66",
        ),
        2025: (
            "tenforty-b72.81",
            "tenforty-b72.82",
            "tenforty-s48h.66",
        ),
    },
    S.UT: _both_years("tenforty-b72.83", "tenforty-b72.84"),
    S.VA: _both_years("tenforty-b72.37", "tenforty-b72.42", "tenforty-nuc6"),
    S.VT: _both_years(
        "tenforty-b72.20",
        "tenforty-b72.42",
        "tenforty-b72.47",
        "tenforty-nuc6",
        "tenforty-tj2.20",
    ),
    S.WI: _both_years("tenforty-b72.20", "tenforty-nuc6"),
    S.WV: _both_years("tenforty-b72.42", "tenforty-tj2.20"),
}

KNOWN_GRAPH_DEFECTS: dict[tuple[OTSState, int], tuple[str, ...]] = {
    (state, year): beads
    for state, by_year in _DEFECTS_BY_STATE.items()
    for year, beads in by_year.items()
}
"""Open graph-side defect beads, per return."""

UNSIGNED_DEFECT_BEADS: frozenset[str] = frozenset(
    {
        "tenforty-b72.20",
        "tenforty-b72.37",
        "tenforty-b72.38",
        "tenforty-b72.40",
        "tenforty-b72.46",
        "tenforty-b72.47",
        "tenforty-b72.68",
        "tenforty-b72.69",
        "tenforty-b72.70",
        "tenforty-b72.71",
        "tenforty-b72.86",
        "tenforty-nuc6",
        "tenforty-jusn",
        "tenforty-scvq",
        "tenforty-yu51",
    }
)
"""Open defect beads no test signature records yet (tenforty-b72.23).

Every other bead in ``KNOWN_GRAPH_DEFECTS`` is backed by a strict signature,
so the scope test notices when its last signature goes away.
"""


OH_REQUIRED_FACT = (
    "policy: graph Ohio Married/Joint requires the explicit state_facts OH "
    "joint-credit fact, which has no default (decided 2026-11-04); admitting "
    "OH to auto scope is a separate decision"
)

POLICY_EXCLUSIONS: dict[tuple[OTSState, int], str] = {
    (S.OH, year): OH_REQUIRED_FACT for year in GRAPH_SCOPE_YEARS
}
"""Returns held out of scope by decision, not by a defect.

These are not defect beads: closing a bead never admits them, and the
staleness checks on ``KNOWN_GRAPH_DEFECTS`` do not apply to them. Removing one
is the decision to admit the return.
"""


def exclusion_reasons(state: OTSState | None, year: int) -> tuple[str, ...]:
    """Why ``backend="auto"`` keeps this return off graph; empty when in scope."""
    if state is None or state == OTSState.NONE or (state, year) in IN_SCOPE:
        return ()
    reasons = KNOWN_GRAPH_DEFECTS.get((state, year), ())
    if (state, year) in POLICY_EXCLUSIONS:
        reasons = (*reasons, POLICY_EXCLUSIONS[(state, year)])
    if (state, year) not in OFFICIAL_FIXTURES:
        reasons = (*reasons, EVIDENCE)
    return reasons


def graph_state_in_scope(state: OTSState | None, year: int) -> bool:
    """Whether ``backend="auto"`` may send this state's return to graph.

    A federal-only return (no state) is always in scope; a state return only by
    its entry in ``IN_SCOPE``.
    """
    if state is None or state == OTSState.NONE:
        return True
    return (state, year) in IN_SCOPE
