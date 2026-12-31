"""On a graph-only install an omitted backend is "auto", as on every install."""

import pytest

import tenforty
from tenforty import (
    BackendUnavailableError,
    UnsupportedInputError,
    UnsupportedReturnError,
    _ots_extension,
)
from tenforty.backends import OTSBackend, get_backend

from .fixtures.helpers import out_of_scope_ots_state

# Every OTS-served 2024-2025 state is in graph scope, so the out-of-scope OTS
# witness is held out by a fixture (tests/fixtures/helpers.py).
pytestmark = [
    pytest.mark.requires_graph,
    pytest.mark.usefixtures("held_out_ots_witness"),
]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", [None, "IL"])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_graph_only_scalar_default_equals_auto(
    graph_only_install, year, state, on_error
):
    """Bare supported returns use exactly the existing auto route and values."""
    args = dict(year=year, state=state, w2_income=75_000, on_error=on_error)
    assert tenforty.evaluate_return(**args) == tenforty.evaluate_return(
        **args, backend="auto"
    )


@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.parametrize("state", [None, "IL"])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_graph_only_batch_default_equals_auto(
    graph_only_install, mode, state, on_error
):
    """Both batch modes route supported years before evaluating any row."""
    args = dict(
        year=[2024, 2025],
        state=state,
        w2_income=[50_000, 75_000],
        mode=mode,
        on_error=on_error,
    )
    assert tenforty.evaluate_returns(**args).equals(
        tenforty.evaluate_returns(**args, backend="auto")
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", [None, "IL"])
def test_graph_only_backend_default_equals_auto(graph_only_install, year, state):
    """get_backend's omitted choice is the same cached object as auto."""
    assert get_backend(year=year, state=state) is get_backend("auto", year, state)


def _request(entry, args):
    if entry == "get_backend":
        return get_backend(**args)
    if entry == "scalar":
        return tenforty.evaluate_return(w2_income=75_000, **args)
    return tenforty.evaluate_returns(w2_income=[50_000, 75_000], mode=entry, **args)


@pytest.mark.parametrize("entry", ["get_backend", "scalar", "cross", "zip"])
@pytest.mark.parametrize(
    ("year", "state"),
    [
        (2018, None),
        (2023, None),
        (2025, out_of_scope_ots_state(2025)[0]),
        (2025, "CO"),
    ],
)
def test_graph_only_default_refusal_matches_auto(
    graph_only_install, entry, year, state
):
    """Default and auto preserve routing error precedence and remedy text."""
    args = dict(year=year, state=state)
    with pytest.raises((BackendUnavailableError, UnsupportedReturnError)) as auto:
        _request(entry, dict(args, backend="auto"))
    with pytest.raises(type(auto.value)) as default:
        _request(entry, args)
    assert str(default.value) == str(auto.value)


@pytest.mark.parametrize("entry", ["get_backend", "scalar", "cross", "zip"])
def test_explicit_ots_is_never_reinterpreted(graph_only_install, entry):
    """An explicit OTS request is never sent to graph.

    An OTS year stays unavailable without the extension; a graph-only year is
    refused as graph-only, the same refusal every install gives.
    """
    with pytest.raises(BackendUnavailableError):
        _request(entry, dict(year=2023, backend="ots"))
    with pytest.raises(UnsupportedReturnError) as refusal:
        _request(entry, dict(year=2025, backend="ots"))
    assert refusal.value.code == "graph_only_year"


@pytest.mark.parametrize("entry", ["get_backend", "scalar", "cross", "zip"])
def test_explicit_none_is_not_omission(graph_only_install, entry):
    """None remains an invalid explicit choice rather than selecting auto."""
    with pytest.raises(ValueError, match="Unknown backend: None"):
        _request(entry, dict(year=2025, backend=None))


def test_present_but_unavailable_ots_leaves_the_default_auto(monkeypatch):
    """Default selection depends on neither installed nor available OTS.

    With OTS installed but unavailable, the default still routes 2025 to graph,
    and a year only OTS computes raises BackendUnavailableError, as under auto.
    """
    monkeypatch.setattr(_ots_extension, "ots_extension_installed", lambda: True)
    monkeypatch.setattr(OTSBackend, "is_available", lambda self: False)
    assert get_backend(year=2025).name == "graph"
    assert get_backend("auto", 2025).name == "graph"
    with pytest.raises(BackendUnavailableError):
        get_backend(year=2023)
    with pytest.raises(BackendUnavailableError):
        get_backend("auto", 2023)


@pytest.mark.parametrize("entry", ["scalar", "cross", "zip"])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_default_still_requires_mississippi_spouse_facts(
    graph_only_install, monkeypatch, entry, on_error
):
    """Default graph selection cannot bypass required facts or preflight."""

    def evaluated(*args, **kwargs):
        pytest.fail("a return was evaluated before required facts were checked")

    monkeypatch.setattr(tenforty.core, "_evaluate_with_engine", evaluated)
    monkeypatch.setattr(tenforty.core, "_graph_batch_outputs", evaluated)
    args = dict(year=2024, state="MS", filing_status="Married/Joint", on_error=on_error)
    with pytest.raises(UnsupportedInputError) as auto:
        _request(entry, dict(args, backend="auto"))
    with pytest.raises(UnsupportedInputError) as default:
        _request(entry, args)
    assert str(default.value) == str(auto.value)


def test_public_signatures_show_the_auto_default():
    """Every public default is the literal "auto", readable in the signature."""
    import inspect

    for function in (tenforty.evaluate_return, tenforty.evaluate_returns, get_backend):
        signature = inspect.signature(function)
        assert signature.parameters["backend"].default == "auto"
        assert str(signature.parameters["backend"]).endswith("= 'auto'")
