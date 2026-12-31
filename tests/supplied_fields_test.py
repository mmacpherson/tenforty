"""What the public evaluation entry points treat as supplied, and how they bind it.

``evaluate_return`` and ``evaluate_returns`` record the names the caller
passed, before defaults, and make them each input's ``model_fields_set``. A
bound state fact is written when its value is nonzero or the caller passed
its field: an omitted default is left to the fact's absence policy, and an
explicit 0 is written, on the scalar path, both batch modes and the batch's
row-by-row fallback alike.
"""

from __future__ import annotations

import inspect
import pydoc
import warnings
from collections.abc import Callable
from fractions import Fraction
from typing import Any
from unittest.mock import patch

import pytest

import tenforty
from tenforty.backends import graph as graph_backend
from tenforty.backends.graph import GraphBackend, _form_for
from tenforty.models import (
    InterpretedTaxReturn,
    LegacyItemizedDeductionsWarning,
    OTSState,
)

PUBLIC = [tenforty.evaluate_return, tenforty.evaluate_returns]


def _line_after(frame) -> int:
    return frame.f_lineno + 1


def _format(value: Any) -> str:
    if isinstance(value, bool):
        return "1" if value else "0"
    fraction = (
        Fraction(str(float(value))) if isinstance(value, float) else Fraction(value)
    )
    if fraction.denominator == 1:
        return str(fraction.numerator)
    return f"{fraction.numerator}/{fraction.denominator}"


class _RuntimeSpy:
    def __init__(self, real_cls: Any, rows: list[dict], graph: Any, status: Any):
        self._inner = real_cls(getattr(graph, "_inner", graph), status)
        self._writes: dict[str, Any] = {}
        rows.append(self._writes)

    def set(self, node: str, value: Any) -> Any:
        self._writes[node] = value
        return self._inner.set(node, value)

    def set_difference(self, node: str, left: Any, right: Any) -> Any:
        self._writes[node] = left - right
        return self._inner.set_difference(node, left, right)

    def __getattr__(self, name: str) -> Any:
        return getattr(self._inner, name)


class _GraphSpy:
    def __init__(self, inner: Any, rows: list[dict]):
        self._inner = inner
        self._rows = rows

    def eval_scenarios_zip(self, inputs: dict, statuses: list, *args, **kwargs):
        for index in range(len(statuses)):
            self._rows.append(
                {
                    node: values[index]
                    for node, values in inputs.items()
                    if values[index] is not None
                }
            )
        return self._inner.eval_scenarios_zip(inputs, statuses, *args, **kwargs)

    def __getattr__(self, name: str) -> Any:
        return getattr(self._inner, name)


def _bound_writes(
    call: Callable[[], Any], state: str, year: int, *, fallback: bool = False
) -> list[dict[str, str]]:
    """Each evaluated row's bound-fact writes, as the runtime or batch received them."""
    form = _form_for(OTSState(state), year)
    bound = {fact["node"] for fact in form["facts"] if fact["kind"] == "bound"}
    runtime_rows: list[dict] = []
    batch_rows: list[dict] = []
    from tenforty.graphlib import graphlib as native_graphlib

    real_runtime = native_graphlib._ExactRuntime
    real_graph = graph_backend._load_exact_graph

    def failing_batch(*args: Any, **kwargs: Any) -> Any:
        raise RuntimeError("forced row-by-row fallback")

    with (
        patch.object(
            native_graphlib,
            "_ExactRuntime",
            side_effect=lambda graph, status: _RuntimeSpy(
                real_runtime, runtime_rows, graph, status
            ),
        ),
        patch.object(
            graph_backend,
            "_load_exact_graph",
            side_effect=lambda year: _GraphSpy(real_graph(year), batch_rows),
        ),
        patch.object(
            GraphBackend,
            "evaluate_batch",
            failing_batch if fallback else GraphBackend.evaluate_batch,
        ),
    ):
        call()
    rows = batch_rows if batch_rows else runtime_rows
    return [
        {node: _format(value) for node, value in row.items() if node in bound}
        for row in rows
    ]


NY = {"year": 2025, "state": "NY", "filing_status": "Single", "w2_income": 90_000}
PA = {"year": 2025, "state": "PA", "filing_status": "Single", "w2_income": 75_000}
NY_DEPENDENTS = "ny_it201_Dependents"


def _scalar(base: dict, **kwargs: Any) -> Callable[[], Any]:
    return lambda: tenforty.evaluate_return(**base, backend="graph", **kwargs)


def _batch(mode: str, base: dict, **kwargs: Any) -> Callable[[], Any]:
    return lambda: tenforty.evaluate_returns(
        **base, backend="graph", mode=mode, on_error="ignore", **kwargs
    )


PATHS: dict[str, tuple[Callable[..., Callable[[], Any]], bool]] = {
    "scalar": (_scalar, False),
    "cross": (lambda base, **kw: _batch("cross", base, **kw), False),
    "zip": (lambda base, **kw: _batch("zip", base, **kw), False),
    "fallback_cross": (lambda base, **kw: _batch("cross", base, **kw), True),
    "fallback_zip": (lambda base, **kw: _batch("zip", base, **kw), True),
}


@pytest.mark.requires_graph
@pytest.mark.parametrize("path", sorted(PATHS))
@pytest.mark.parametrize(
    ("given", "expected"),
    [
        ({}, {}),
        ({"num_dependents": 0}, {NY_DEPENDENTS: "0"}),
        ({"num_dependents": 2}, {NY_DEPENDENTS: "2"}),
        ({"schedule_1_income": 0}, {"ny_it201_Schedule1Income": "0"}),
    ],
    ids=["omitted", "explicit_zero", "nonzero", "explicit_zero_amount"],
)
def test_every_path_binds_only_supplied_or_nonzero_facts(
    path: str, given: dict, expected: dict
) -> None:
    """Omitted writes nothing on every path; an explicit 0 writes "0" on every path."""
    make, fallback = PATHS[path]
    rows = _bound_writes(make(NY, **given), "NY", 2025, fallback=fallback)
    assert rows
    assert all(row == expected for row in rows), rows


@pytest.mark.requires_graph
@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.parametrize("fallback", [False, True])
def test_batch_rows_bind_their_own_explicit_values(mode: str, fallback: bool) -> None:
    """A list of explicit values binds each row's own value, 0 included."""
    rows = _bound_writes(
        _batch(mode, NY, num_dependents=[0, 2]), "NY", 2025, fallback=fallback
    )
    distinct = {tuple(sorted(row.items())) for row in rows}
    assert distinct == {((NY_DEPENDENTS, "0"),), ((NY_DEPENDENTS, "2"),)}
    if not fallback:
        assert rows == [{NY_DEPENDENTS: "0"}, {NY_DEPENDENTS: "2"}]


@pytest.mark.requires_graph
@pytest.mark.parametrize("path", sorted(PATHS))
def test_every_path_keeps_a_derived_nonzero_write(path: str) -> None:
    """Ordinary dividends lifted to qualified reach PA line 3 on every path."""
    make, fallback = PATHS[path]
    rows = _bound_writes(
        make(PA, qualified_dividends=500), "PA", 2025, fallback=fallback
    )
    assert rows
    assert all(
        row
        == {"pa_40_L1a_gross_compensation": "75000", "pa_40_L3_dividend_income": "500"}
        for row in rows
    ), rows


@pytest.mark.parametrize("public", PUBLIC, ids=lambda f: f.__name__)
def test_public_signature_survives_every_introspection(public: Callable) -> None:
    """signature, getfullargspec, help() and unwrap all see the real function."""
    unwrapped = inspect.unwrap(public)
    assert unwrapped is not public
    assert inspect.signature(public) == inspect.signature(unwrapped)
    spec = inspect.getfullargspec(public)
    assert spec == inspect.getfullargspec(unwrapped)
    assert spec.args[:3] == ["year", "state", "filing_status"]
    assert len(spec.args) > 20
    rendered = pydoc.render_doc(public, renderer=pydoc.plaintext)
    after_name = rendered.split(f"{public.__name__}(", 1)[1]
    assert after_name.lstrip().startswith("year: ")
    assert (public.__doc__ or "").split("\n")[0] in rendered


@pytest.mark.requires_graph
def test_unwrapped_evaluate_return_is_operational() -> None:
    """The function under the wrapper evaluates a valid call, not a stub."""
    kwargs = {"year": 2025, "w2_income": 50_000, "backend": "graph"}
    result = inspect.unwrap(tenforty.evaluate_return)(**kwargs)
    assert isinstance(result, InterpretedTaxReturn)
    assert result.model_dump() == tenforty.evaluate_return(**kwargs).model_dump()
    assert isinstance(
        inspect.unwrap(tenforty.evaluate_return)(2025), InterpretedTaxReturn
    )


@pytest.mark.requires_graph
def test_unwrapped_evaluate_returns_is_operational() -> None:
    """The batch function under the wrapper evaluates a valid call, not a stub."""
    kwargs = {"year": 2025, "w2_income": [50_000, 60_000], "backend": "graph"}
    frame = inspect.unwrap(tenforty.evaluate_returns)(**kwargs)
    assert frame.equals(tenforty.evaluate_returns(**kwargs))


@pytest.mark.parametrize("public", PUBLIC, ids=lambda f: f.__name__)
@pytest.mark.parametrize(
    ("args", "kwargs"),
    [
        ((), {"foo": 1}),
        ((), {"w2_incom": 1}),
        (tuple(range(40)), {}),
        ((2025,), {"year": 2024}),
        ((), {"_supplied": frozenset()}),
        ((), {"supplied": frozenset()}),
    ],
    ids=["unknown", "misspelled", "too_many", "duplicate", "private", "supplied"],
)
def test_refused_calls_raise_pythons_own_type_error(
    public: Callable, args: tuple, kwargs: dict
) -> None:
    """A call the signature refuses raises the plain function's TypeError text."""
    with pytest.raises(TypeError) as native:
        inspect.unwrap(public)(*args, **kwargs)
    with pytest.raises(TypeError) as wrapped:
        public(*args, **kwargs)
    assert str(wrapped.value) == str(native.value) + " Next: " + wrapped.value.next_call
    assert str(wrapped.value).startswith(f"{public.__name__}()")


def _legacy_warnings(caught: list) -> list[warnings.WarningMessage]:
    return [w for w in caught if w.category is LegacyItemizedDeductionsWarning]


@pytest.mark.requires_graph
def test_scalar_warnings_point_at_the_callers_line() -> None:
    """Legacy itemized and on_error="warn" warnings name the caller's line."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        tenforty.evaluate_return(year=2025, itemized_deductions=1, backend="graph")
    [legacy] = _legacy_warnings(caught)
    assert (legacy.filename, legacy.lineno) == (__file__, line)

    def fail(*args: Any, **kwargs: Any) -> Any:
        raise RuntimeError("forced failure")

    with (
        patch.object(GraphBackend, "evaluate", fail),
        warnings.catch_warnings(record=True) as caught,
    ):
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        tenforty.evaluate_return(year=2025, on_error="warn", backend="graph")
    [failed] = [w for w in caught if w.category is RuntimeWarning]
    assert (failed.filename, failed.lineno) == (__file__, line)


@pytest.mark.requires_graph
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_batch_legacy_warning_points_at_the_callers_line(mode: str) -> None:
    """The batch's legacy itemized warning names the caller's line."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        tenforty.evaluate_returns(
            itemized_deductions=[0, 1], backend="graph", mode=mode
        )
    [legacy] = _legacy_warnings(caught)
    assert (legacy.filename, legacy.lineno) == (__file__, line)
