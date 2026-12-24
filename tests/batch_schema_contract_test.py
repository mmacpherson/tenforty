"""One evaluate_returns frame schema for both backends and every mode (aqx.4.1.4).

Columns are the request inputs in signature order, then the return fields in
model order. The echo is the caller's request after broadcasting, in the
declared dtypes, before any engine normalization. Dtypes are declared, never
inferred from values.
"""

import inspect
import itertools
import math

import polars as pl
import pytest

import tenforty
from tenforty.backends import GraphBackend
from tenforty.models import NUMERIC_OUTPUT_FIELDS, TaxReturnInput

from .fixtures.ots_deprecation import explicit_ots_warning

pytestmark = pytest.mark.requires_graph

_OPTIONS = {"on_error", "backend", "mode", "allow_unvalidated"}
PARAMETERS = [
    name
    for name in inspect.signature(tenforty.evaluate_returns).parameters
    if name not in _OPTIONS
]
# federal_itemized is echoed as its two amounts, at its own signature position.
FEDERAL_ITEMIZED_COLUMNS = ["federal_itemized_regular_tax", "federal_itemized_amt"]
INPUT_COLUMNS = [
    column
    for name in PARAMETERS
    for column in (FEDERAL_ITEMIZED_COLUMNS if name == "federal_itemized" else [name])
]
OUTPUT_COLUMNS = list(NUMERIC_OUTPUT_FIELDS)
METADATA_COLUMNS = ["assumptions"]
COLUMNS = INPUT_COLUMNS + OUTPUT_COLUMNS + METADATA_COLUMNS


def _input_dtype(name: str) -> pl.DataType:
    if name == "state_facts":
        return pl.String
    if name in FEDERAL_ITEMIZED_COLUMNS:
        return pl.Float64
    if name in {"year", "num_dependents", "num_ctc_dependents", "num_eitc_children"}:
        return pl.Int64
    if name in {"state", "filing_status", "standard_or_itemized"}:
        return pl.String
    if TaxReturnInput.model_fields[name].annotation in (bool, bool | None):
        return pl.Boolean
    return pl.Float64


SCHEMA = pl.Schema(
    [(name, _input_dtype(name)) for name in INPUT_COLUMNS]
    + [(name, pl.Float64) for name in OUTPUT_COLUMNS]
    + [("assumptions", pl.List(pl.String))]
)

GRID = {
    "year": 2024,
    "state": [None, "CA"],
    "filing_status": ["Single", "Married/Joint"],
    "standard_or_itemized": ["Auto", "Standard", "Itemized"],
    "w2_income": [50_000, 120_000],
    "qbi_is_sstb": [False, True],
    "self_employment_income": 10_000.0,
}
# backend="auto" routes the CA and NY rows to OTS.
BACKENDS = ["ots", "graph", pytest.param("auto", marks=pytest.mark.requires_ots)]


def _request_rows(call: dict, mode: str) -> list[dict]:
    """Return the caller's rows in the documented order, before any evaluation."""
    defaults = {
        name: parameter.default
        for name, parameter in inspect.signature(
            tenforty.evaluate_returns
        ).parameters.items()
        if name in PARAMETERS
    }
    axes = {
        name: value if isinstance(value, list) else [value]
        for name, value in (defaults | call).items()
        if name in PARAMETERS
    }
    if mode == "cross":
        rows = [
            dict(zip(PARAMETERS, combo, strict=True))
            for combo in itertools.product(*(axes[name] for name in PARAMETERS))
        ]
    else:
        lengths = {len(values) for values in axes.values() if len(values) != 1}
        n = lengths.pop() if lengths else 1
        rows = [
            {
                name: values[i] if len(values) > 1 else values[0]
                for name, values in axes.items()
            }
            for i in range(n)
        ]
    return [_echo_columns(row) for row in rows]


def _echo_columns(row: dict) -> dict:
    """Expand a request row's federal_itemized into its two echo columns."""
    model = row.pop("federal_itemized")
    amounts = (None, None) if model is None else (model.regular_tax, model.amt)
    return row | dict(zip(FEDERAL_ITEMIZED_COLUMNS, amounts, strict=True))


def _assert_contract(frame: pl.DataFrame, call: dict, mode: str) -> None:
    assert frame.columns == COLUMNS
    assert frame.schema == SCHEMA
    expected = _request_rows(call, mode)
    assert frame.height == len(expected)
    echoed = frame.select(INPUT_COLUMNS).to_dicts()
    for got, want in zip(echoed, expected, strict=True):
        for name in INPUT_COLUMNS:
            want_value = want[name]
            if SCHEMA[name] == pl.Float64 and want_value is not None:
                want_value = float(want_value)
            assert got[name] == want_value, name


@pytest.mark.parametrize("backend", BACKENDS)
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_frame_schema_order_and_echo(backend, mode):
    """Columns, dtypes, row order and input echo are the same everywhere."""
    call = (
        GRID
        if mode == "cross"
        else {
            "year": [2024, 2025, 2024],
            "state": [None, "CA", "NY"],
            "filing_status": ["Single", "Married/Joint", "Head_of_House"],
            "w2_income": [50_000, 80_000.0, 30_000],
            "qbi_is_sstb": [False, True, False],
        }
    )
    with explicit_ots_warning(backend, call["year"]):
        frame = tenforty.evaluate_returns(
            **call, mode=mode, backend=backend, allow_unvalidated=True
        )
    _assert_contract(frame, call, mode)


@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.requires_ots
def test_backends_agree_on_everything_but_values(mode):
    """OTS and graph frames differ only in output values."""
    call = GRID if mode == "cross" else {"w2_income": [1.0, 2.0], "year": 2025}
    with explicit_ots_warning("ots", call["year"]):
        ots = tenforty.evaluate_returns(**call, mode=mode, backend="ots")
    graph = tenforty.evaluate_returns(
        **call, mode=mode, backend="graph", allow_unvalidated=True
    )
    assert ots.schema == graph.schema
    assert ots.select(INPUT_COLUMNS).equals(graph.select(INPUT_COLUMNS))


@pytest.mark.requires_ots
def test_mixed_year_auto_frame_has_one_schema():
    """A frame mixing engines needs no dtype inference."""
    call = {"year": [2022, 2024], "w2_income": [40_000, 90_000], "qbi_is_sstb": True}
    for mode in ("cross", "zip"):
        frame = tenforty.evaluate_returns(**call, mode=mode, backend="auto")
        _assert_contract(frame, call, mode)


def test_graph_column_order_is_deterministic():
    """Identical calls return identical column orders."""
    orders = {
        tuple(
            tenforty.evaluate_returns(
                **GRID, backend="graph", allow_unvalidated=True
            ).columns
        )
        for _ in range(5)
    }
    assert len(orders) == 1


def test_dividends_echo_the_callers_values():
    """The echo is the request, not the normalized model input."""
    frame = tenforty.evaluate_returns(
        year=2024,
        ordinary_dividends=1_000.0,
        qualified_dividends=2_000.0,
        backend="graph",
    )
    assert frame.select("ordinary_dividends", "qualified_dividends").row(0) == (
        1_000.0,
        2_000.0,
    )


def test_derived_inputs_are_not_columns():
    """Graph-internal derived inputs stay out of the public frame."""
    frame = tenforty.evaluate_returns(year=2024, w2_income=1.0, backend="graph")
    assert "schedule_se_ss_wages" not in frame.columns
    assert "schedule_8812_qualifying_children" not in frame.columns
    assert "schedule_8812_other_dependents" not in frame.columns


@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_failed_rows_keep_the_schema(monkeypatch, mode):
    """A failed row and a batch fallback do not change columns or dtypes."""

    def fail(self, *args, **kwargs):
        raise RuntimeError("injected")

    monkeypatch.setattr(GraphBackend, "evaluate_batch", fail)
    monkeypatch.setattr(GraphBackend, "evaluate", fail)
    call = {"year": 2024, "w2_income": [10_000, 20_000]}
    frame = tenforty.evaluate_returns(
        **call, mode=mode, backend="graph", on_error="ignore", allow_unvalidated=True
    )
    _assert_contract(frame, call, mode)
    assert all(math.isnan(value) for value in frame.select(OUTPUT_COLUMNS).row(0))
    assert frame["assumptions"][0] is None


@pytest.mark.requires_ots
def test_scalar_and_batch_agree_on_output_fields():
    """A one-row batch carries the same outputs as evaluate_return."""
    for backend in ("ots", "graph"):
        with explicit_ots_warning(backend, 2024):
            scalar = tenforty.evaluate_return(
                year=2024, w2_income=75_000, backend=backend
            )
        with explicit_ots_warning(backend, 2024):
            row = tenforty.evaluate_returns(
                year=2024, w2_income=75_000, backend=backend
            ).row(0, named=True)
        for field in OUTPUT_COLUMNS:
            assert row[field] == pytest.approx(getattr(scalar, field)), field


# A "mixed" batch carries a 2022 row, which only OTS computes.
KINDS = [
    "empty",
    "success",
    "failed",
    pytest.param("mixed", marks=pytest.mark.requires_ots),
]


def _call_for(kind: str, mode: str, backend: str) -> dict:
    if kind == "empty":
        return {"year": 2024, "w2_income": []}
    if kind == "mixed":
        return {"year": [2022, 2024], "w2_income": [40_000, 90_000]}
    if mode == "cross":
        return GRID
    return {
        "year": 2024,
        "filing_status": ["Single", "Married/Joint"],
        "w2_income": [50_000, 70_000.0],
        "qbi_is_sstb": [True, False],
    }


@pytest.fixture
def every_engine_fails(monkeypatch):
    """Make both engines fail every return."""
    from tenforty import core

    def fail(*args, **kwargs):
        raise RuntimeError("injected")

    monkeypatch.setattr(GraphBackend, "evaluate_batch", fail)
    monkeypatch.setattr(GraphBackend, "evaluate", fail)
    monkeypatch.setattr(core, "evaluate_natural_input_form", fail)


@pytest.mark.parametrize("kind", KINDS)
@pytest.mark.parametrize("backend", ["ots", "graph"])
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_schema_is_identical_for_every_kind_of_batch(request, kind, backend, mode):
    """Empty, successful, failed and mixed-engine frames share one schema."""
    if kind == "failed":
        request.getfixturevalue("every_engine_fails")
    if kind == "mixed":
        backend = "auto"
    call = _call_for(kind, mode, backend)
    routed_years = [] if (kind, mode) == ("empty", "zip") else call["year"]
    with explicit_ots_warning(backend, routed_years):
        frame = tenforty.evaluate_returns(
            **call,
            mode=mode,
            backend=backend,
            on_error="ignore",
            allow_unvalidated=True,
        )
    _assert_contract(frame, call, mode)
    if kind == "empty":
        assert frame.height == 0
    if kind == "failed":
        assert frame.height > 0
        assert all(
            math.isnan(value)
            for row in frame.select(OUTPUT_COLUMNS).rows()
            for value in row
        )


ECHO_COERCION_CASES = [
    pytest.param({"qbi_is_sstb": "false"}, "qbi_is_sstb", False, id="bool-string"),
    pytest.param({"num_dependents": "1.0"}, "num_dependents", 1, id="int-string"),
    pytest.param({"state": "NONE-ENUM"}, "state", None, id="state-none-enum"),
]


@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
@pytest.mark.parametrize("backend", ["ots", "graph"])
@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.parametrize(("inputs", "column", "echoed"), ECHO_COERCION_CASES)
def test_echo_uses_the_validated_field_value(
    inputs, column, echoed, mode, backend, on_error
):
    """The echo is the value validation accepted, in the declared dtype."""
    from tenforty.models import OTSState

    call = {
        name: OTSState.NONE if value == "NONE-ENUM" else value
        for name, value in inputs.items()
    }
    with explicit_ots_warning(backend, 2024):
        frame = tenforty.evaluate_returns(
            year=2024,
            w2_income=[50_000.0, 60_000.0],
            **call,
            mode=mode,
            backend=backend,
            on_error=on_error,
            allow_unvalidated=True,
        )
    assert frame.schema == SCHEMA
    assert frame[column].to_list() == [echoed, echoed]
    assert _none_nan_outputs(frame)


def _none_nan_outputs(frame: pl.DataFrame) -> bool:
    """No output is NaN; a null rate means "not defined", not a failed return."""
    return not any(
        value is not None and math.isnan(value)
        for row in frame.select(OUTPUT_COLUMNS).rows()
        for value in row
    )
