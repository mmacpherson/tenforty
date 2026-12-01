"""Accepted error-only contract, independent of graph activation."""

import importlib
import json

import pytest


@pytest.mark.parametrize(
    ("code", "class_name"),
    [
        *[
            (code, "GraphInputError")
            for code in (
                "invalid_json",
                "schema_version",
                "unknown_variant",
                "invalid_scalar",
                "invalid_limits",
                "invalid_quantizer",
                "invalid_phase_out",
                "invalid_threshold",
                "unknown_input",
                "node_name_not_found",
                "node_not_found",
                "table_not_found",
                "nonfinite_input",
                "invalid_config",
                "invalid_seed",
                "invalid_axis",
                "duplicate_axis",
                "no_such_input",
                "required_fact",
                "invariant_failed",
                "fact_value_domain",
                "stub_write",
                "unknown_invariant",
                "non_writable_node",
                "discrete_axis",
            )
        ],
        *[
            (code, "GraphDomainError")
            for code in (
                "float_overflow",
                "division_by_zero",
                "cycle",
                "invariant_integer_domain",
            )
        ],
        ("resource_limit", "GraphResourceError"),
        ("unresolved_side", "GraphDirectionalError"),
        ("unresolved_limit", "GraphDirectionalError"),
        *[
            (code, "GraphSolverError")
            for code in (
                "no_bracket",
                "no_progress",
                "iteration_limit",
                "bracket_exhausted",
                "replay_mismatch",
            )
        ],
    ],
)
def test_native_code_maps_to_value_error_compatible_class(code, class_name):
    """Known native kinds get one deterministic Python category."""
    errors = importlib.import_module("tenforty.errors")
    error = errors._from_record(
        {"code": code, "stage": "directional", "message": "witness"}
    )
    assert type(error) is getattr(errors, class_name)
    assert isinstance(error, ValueError)
    assert error.code == code
    assert error.stage == "directional"
    assert error.node is None and error.operand is None and error.row is None


def test_error_record_has_immutable_defensive_nested_details_and_json_copy():
    """Caller mutation cannot alter attributes or serialized evidence."""
    errors = importlib.import_module("tenforty.errors")
    details = {
        "endpoints": [{"bits": "3ff0000000000000", "coordinate": {"n": "1", "d": "1"}}]
    }
    error = errors.GraphSolverError(
        "local bracket exhausted",
        code="bracket_exhausted",
        stage="solve",
        details=details,
    )
    details["endpoints"][0]["coordinate"]["n"] = "999"
    assert error.details["endpoints"][0]["coordinate"]["n"] == "1"
    with pytest.raises((TypeError, AttributeError)):
        error.details["endpoints"][0]["coordinate"]["n"] = "2"
    with pytest.raises(AttributeError):
        error.code = "other"
    record = error.as_dict()
    assert set(record) == {
        "category",
        "code",
        "stage",
        "node",
        "operand",
        "name",
        "field",
        "row",
        "identifier",
        "details",
        "message",
    }
    assert record["category"] == "solver" and record["node"] is None
    assert json.loads(json.dumps(record)) == record
    record["details"]["endpoints"][0]["coordinate"]["n"] = "3"
    assert error.details["endpoints"][0]["coordinate"]["n"] == "1"


def test_unknown_native_code_uses_explicit_internal_fallback():
    """An unknown producer variant cannot masquerade as user or proof error."""
    errors = importlib.import_module("tenforty.errors")
    error = errors._from_record(
        {
            "code": "unexpected_native_variant",
            "stage": "solve",
            "node": 91,
            "message": "secret debug",
        }
    )
    assert type(error) is errors.GraphRuntimeError
    assert error.code == "internal_error"
    assert error.stage == "internal"
    assert error.node is None
    assert error.as_dict()["category"] == "internal"
    assert "secret debug" not in str(error)


def test_error_classes_are_available_without_loading_graph_extension():
    """Package import keeps OTS-only installations independent of graphlib."""
    import tenforty

    errors = importlib.import_module("tenforty.errors")
    assert tenforty.GraphRuntimeError is errors.GraphRuntimeError
    assert tenforty.GraphDirectionalError is errors.GraphDirectionalError


def test_replay_mismatch_is_solver_error_at_replay_stage():
    """A failed mandatory verification cannot be returned as success."""
    errors = importlib.import_module("tenforty.errors")
    error = errors._from_record(
        {
            "code": "replay_mismatch",
            "stage": "replay",
            "message": "replay did not satisfy the target",
        }
    )
    assert type(error) is errors.GraphSolverError
    assert error.code == "replay_mismatch" and error.stage == "replay"


def test_invariant_resource_failure_keeps_identifier_and_no_fake_node():
    """PR2 invariant exhaustion retains source provenance."""
    errors = importlib.import_module("tenforty.errors")
    error = errors._from_record(
        {
            "code": "resource_limit",
            "stage": "invariant",
            "identifier": "ms.example",
            "message": "invariant budget",
        }
    )
    assert type(error) is errors.GraphResourceError
    assert error.identifier == "ms.example" and error.node is None


def test_root_error_import_does_not_touch_optional_graph_extension(tmp_path):
    """A broken optional extension cannot prevent OTS-only package import."""
    import os
    import subprocess
    import sys
    from pathlib import Path

    source = str(Path(__file__).resolve().parents[1] / "src")
    script = f"""
import importlib.abc, sys
sys.path.insert(0, {source!r})
class BlockGraph(importlib.abc.MetaPathFinder):
    def find_spec(self, fullname, path=None, target=None):
        if fullname == "tenforty.graphlib" or fullname.startswith("tenforty.graphlib."):
            raise AssertionError("optional graph extension was imported")
sys.meta_path.insert(0, BlockGraph())
import tenforty
from tenforty.errors import GraphRuntimeError
assert tenforty.GraphRuntimeError is GraphRuntimeError
"""
    subprocess.run(
        [sys.executable, "-I", "-c", script],
        cwd=tmp_path,
        env=os.environ,
        check=True,
        capture_output=True,
        text=True,
    )


@pytest.mark.parametrize("details", [float("nan"), {"bad": float("inf")}, {1: "bad"}])
def test_error_details_must_be_json_safe_mapping(details):
    """Nonfinite or structurally invalid detail payloads fail closed."""
    errors = importlib.import_module("tenforty.errors")
    with pytest.raises(TypeError):
        errors.GraphDomainError(
            "bad", code="division_by_zero", stage="point", details=details
        )


@pytest.mark.skipif(
    __import__("os").environ.get("TENFORTY_STRUCTURED_ERROR_QA") != "1",
    reason="requires a QA-only graph extension",
)
@pytest.mark.parametrize(
    ("code", "stage", "node", "operand", "class_name"),
    [
        ("unresolved_side", "directional", 7, 4, "GraphDirectionalError"),
        ("unresolved_limit", "directional", 8, 5, "GraphDirectionalError"),
        ("division_by_zero", "point", 3, None, "GraphDomainError"),
        ("resource_limit", "directional", None, None, "GraphResourceError"),
        ("nonfinite_input", "set", None, None, "GraphInputError"),
        ("replay_mismatch", "replay", None, None, "GraphSolverError"),
    ],
)
def test_qa_native_python_adapter_preserves_structured_identity(
    code, stage, node, operand, class_name
):
    """QA-only native records raise the same always-importable error classes."""
    from tenforty.graphlib import graphlib as native

    errors = importlib.import_module("tenforty.errors")
    with pytest.raises(getattr(errors, class_name)) as caught:
        native._qa_raise_structured(code, stage, node, operand)
    error = caught.value
    assert error.code == code and error.stage == stage
    assert error.node == node and error.operand == operand
    assert json.loads(json.dumps(error.as_dict())) == error.as_dict()


@pytest.mark.skipif(
    __import__("os").environ.get("TENFORTY_STRUCTURED_ERROR_QA") != "1",
    reason="requires a QA-only graph extension",
)
def test_qa_module_exports_shared_class_objects_and_nonfinite_is_json_safe():
    """The Python and native surfaces agree on class and detail identity."""
    import tenforty
    import tenforty.graphlib as graphlib
    from tenforty.graphlib import graphlib as native

    assert graphlib.GraphInputError is tenforty.GraphInputError
    with pytest.raises(tenforty.GraphInputError) as caught:
        native._qa_raise_structured("nonfinite_input", "set", None, None)
    assert caught.value.name == "qa"
    assert caught.value.as_dict()["details"] == {}
    assert json.loads(json.dumps(caught.value.as_dict())) == caught.value.as_dict()


def test_invariant_i128_details_roundtrip_as_exact_decimal_strings():
    """Wide comparisons use strings shared with JS, never rounded numbers."""
    errors = importlib.import_module("tenforty.errors")
    error = errors._from_record(
        {
            "code": "invariant_failed",
            "stage": "invariant",
            "identifier": "ms.example",
            "details": {
                "left": "9007199254740993",
                "right": "9007199254740992",
                "op": "<=",
            },
            "message": "predicate failed",
        }
    )
    assert error.as_dict()["details"] == {
        "left": "9007199254740993",
        "right": "9007199254740992",
        "op": "<=",
    }
    with pytest.raises(TypeError):
        errors.GraphInputError(
            "unsafe",
            code="invariant_failed",
            stage="invariant",
            details={"left": 9007199254740993},
        )


@pytest.mark.skipif(
    __import__("os").environ.get("TENFORTY_STRUCTURED_ERROR_QA") != "1",
    reason="requires a QA-only graph extension",
)
def test_qa_native_invariant_wide_integer_details_are_exact_strings():
    """The Rust-to-Python adapter retains i128 comparison operands exactly."""
    import tenforty
    from tenforty.graphlib import graphlib as native

    with pytest.raises(tenforty.GraphInputError) as caught:
        native._qa_raise_structured("invariant_failed", "invariant", None, None)
    assert caught.value.as_dict()["details"] == {
        "left": "9007199254740993",
        "right": "9007199254740992",
        "op": "<=",
    }


def test_wide_float_detail_is_also_rejected_before_js_rounding():
    """Both adapters bound JSON numbers to the same interoperable magnitude."""
    errors = importlib.import_module("tenforty.errors")
    with pytest.raises(TypeError):
        errors.GraphInputError(
            "unsafe",
            code="fact_value_domain",
            stage="set",
            details={"value": float(1 << 53)},
        )
    accepted = errors.GraphInputError(
        "ok", code="fact_value_domain", stage="set", details={"value": -1.5}
    )
    assert accepted.as_dict()["details"]["value"] == -1.5
