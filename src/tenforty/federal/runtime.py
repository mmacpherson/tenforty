"""Federal graph runtime shared by scalar and worksheet requests."""

from __future__ import annotations

import hashlib
import json
import math
from collections.abc import Mapping
from dataclasses import dataclass, field
from decimal import Decimal
from pathlib import Path
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from tenforty.models import Assumption

EXPECTED_SCHEMA_VERSION = 3


class DevelopmentRefusalError(ValueError):
    """Raised when a development artifact, request, preparation, or check is refused."""

    def __init__(
        self,
        reason: str,
        *,
        stage: str,
        field: str | None = None,
        condition: str | None = None,
    ) -> None:
        """Record refusal reason, pipeline stage, and optional offending field."""
        super().__init__(reason)
        self.condition = condition
        self.reason = reason
        self.stage = stage
        self.field = field


class InvalidValue(DevelopmentRefusalError):
    """A malformed input detected by the shared worksheet checks."""


class BindingFailure(DevelopmentRefusalError):
    """The prepared arguments and the graph input inventory disagree."""


@dataclass(frozen=True)
class DevelopmentGraph:
    """Read the graph's input inventory and evaluate values exactly."""

    exact: Any
    inventory: Any

    @classmethod
    def from_json(cls, source: str) -> DevelopmentGraph:
        """Both native loaders consume the same source."""
        from tenforty.graphlib import Graph
        from tenforty.graphlib import graphlib as native

        return cls(
            native._ExactGraph.from_json(source),
            Graph.from_json(source),
        )

    def input_names(self) -> list[str]:
        """Return the input nodes in graph order."""
        return self.inventory.input_names()

    def output_names(self) -> list[str]:
        """Return the published graph outputs."""
        return self.inventory.output_names()

    def runtime(self, status):
        """Construct an independent value evaluator for one row."""
        from tenforty.graphlib import graphlib as native

        return native._ExactRuntime(self.exact, status)


@dataclass(frozen=True)
class LoadedDevelopmentYear:
    """Verified development graph, manifest, and coverage block for one tax year."""

    year: int
    graph: DevelopmentGraph
    manifest: dict[str, Any]
    coverage: dict[str, Any]
    graph_sha256: str


@dataclass(frozen=True)
class PreparedDevelopmentInputs:
    """Admitted filing status and exact 1-to-1 graph input assignments."""

    filing_status: str
    node_inputs: dict[str, float]
    allow_nonzero: tuple[str, ...] = ()
    credit_outputs: Mapping[str, str] = field(default_factory=dict)
    eic_ineligible: bool = False
    check_auto_for_schedule_r: bool = False
    check_business_schedule_r: bool = False
    check_business_type: bool = False
    legacy_itemized: bool = False
    state_tax_node: str | None = None
    state_records: tuple[Assumption, ...] = ()


def _require_non_bool_int(value: Any, *, stage: str, field: str) -> int:
    if isinstance(value, bool) or not isinstance(value, int):
        raise DevelopmentRefusalError(
            f"{field} must be an integer, got {type(value).__name__}",
            stage=stage,
            field=field,
        )
    return value


def _require_str_list(value: Any, *, stage: str, field: str) -> tuple[str, ...]:
    if not isinstance(value, list) or not all(isinstance(item, str) for item in value):
        raise DevelopmentRefusalError(
            f"{field} must be a list of strings",
            stage=stage,
            field=field,
        )
    return tuple(value)


def _filing_status_to_runtime(status: str) -> Any:
    from tenforty.graphlib import FilingStatus

    mapping = {
        "Single": FilingStatus.single,
        "Married/Joint": FilingStatus.married_joint,
        "Married/Sep": FilingStatus.married_separate,
        "Head_of_House": FilingStatus.head_of_household,
        "Widow(er)": FilingStatus.qualifying_widow,
    }
    factory = mapping.get(status)
    if factory is None:
        raise DevelopmentRefusalError(
            f"Unsupported filing status {status!r}",
            stage="admit",
            field="filing_status",
        )
    return factory()


def load_development_year(
    year: int,
    *,
    development_dir: Path,
) -> LoadedDevelopmentYear:
    """Load and authenticate a development-stage graph and manifest pair."""
    year = _require_non_bool_int(year, stage="load", field="year")
    graph_path = development_dir / f"us_tax_graph_{year}.json"
    manifest_path = development_dir / f"us_tax_graph_{year}.manifest.json"
    if not graph_path.is_file():
        raise DevelopmentRefusalError(
            f"Missing development graph {graph_path}",
            stage="load",
            field="graph",
        )
    if not manifest_path.is_file():
        raise DevelopmentRefusalError(
            f"Missing development manifest {manifest_path}",
            stage="load",
            field="manifest",
        )

    graph_bytes = graph_path.read_bytes()
    manifest_bytes = manifest_path.read_bytes()
    try:
        manifest = json.loads(manifest_bytes.decode("utf-8"))
        graph_data = json.loads(graph_bytes.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise DevelopmentRefusalError(
            f"Invalid JSON in development artifact: {exc}",
            stage="load",
            field="artifact",
        ) from exc

    if not isinstance(manifest, dict) or not isinstance(graph_data, dict):
        raise DevelopmentRefusalError(
            "Development graph and manifest must be JSON objects",
            stage="load",
            field="artifact",
        )

    stage = manifest.get("stage")
    if stage != "development":
        raise DevelopmentRefusalError(
            f"Expected manifest stage 'development', got {stage!r}",
            stage="load",
            field="stage",
        )

    manifest_year = manifest.get("year")
    if isinstance(manifest_year, bool) or manifest_year != year:
        raise DevelopmentRefusalError(
            f"Manifest year {manifest_year!r} does not match requested year {year}",
            stage="load",
            field="year",
        )

    meta = graph_data.get("meta")
    if not isinstance(meta, dict):
        raise DevelopmentRefusalError(
            "Graph meta block is missing or invalid",
            stage="load",
            field="meta",
        )
    meta_year = meta.get("year")
    if isinstance(meta_year, bool) or meta_year != year:
        raise DevelopmentRefusalError(
            f"Graph meta year {meta_year!r} does not match requested year {year}",
            stage="load",
            field="meta.year",
        )

    manifest_schema = manifest.get("schema_version")
    meta_schema = meta.get("schema_version")
    if (
        isinstance(manifest_schema, bool)
        or manifest_schema != EXPECTED_SCHEMA_VERSION
        or isinstance(meta_schema, bool)
        or meta_schema != EXPECTED_SCHEMA_VERSION
    ):
        raise DevelopmentRefusalError(
            f"Unsupported schema_version: manifest={manifest_schema!r}, "
            f"graph.meta={meta_schema!r} (expected {EXPECTED_SCHEMA_VERSION})",
            stage="load",
            field="schema_version",
        )

    actual_digest = hashlib.sha256(graph_bytes).hexdigest()
    expected_digest = manifest.get("graph_sha256")
    if not isinstance(expected_digest, str) or expected_digest != actual_digest:
        raise DevelopmentRefusalError(
            f"Graph SHA-256 mismatch: expected {expected_digest!r}, got {actual_digest!r}",
            stage="load",
            field="graph_sha256",
        )

    coverage = manifest.get("coverage")
    if not isinstance(coverage, dict) or not isinstance(coverage.get("kind"), str):
        raise DevelopmentRefusalError(
            "Manifest coverage block is missing or lacks string 'kind'",
            stage="load",
            field="coverage",
        )

    try:
        source = graph_bytes.decode("utf-8")
        graph = DevelopmentGraph.from_json(source)
    except Exception as exc:
        raise DevelopmentRefusalError(
            f"Failed to load development graph into Rust runtime: {exc}",
            stage="load",
            field="graph",
        ) from exc

    return LoadedDevelopmentYear(
        year=year,
        graph=graph,
        manifest=manifest,
        coverage=coverage,
        graph_sha256=actual_digest,
    )


def _check_all_true_flags(
    provided: Any,
    required: tuple[str, ...],
    *,
    bucket: str,
) -> None:
    if not isinstance(provided, Mapping):
        raise DevelopmentRefusalError(
            f"{bucket} must be a mapping",
            stage="admit",
            field=bucket,
        )
    required_set = set(required)
    provided_keys = set(provided.keys())
    missing = sorted(required_set - provided_keys)
    if missing:
        raise DevelopmentRefusalError(
            f"Missing required {bucket}: {', '.join(missing)}",
            stage="admit",
            field=f"{bucket}.{missing[0]}",
        )
    extra = sorted(provided_keys - required_set)
    if extra:
        raise DevelopmentRefusalError(
            f"Unexpected extra {bucket}: {', '.join(extra)}",
            stage="admit",
            field=f"{bucket}.{extra[0]}",
        )
    for name in required:
        val = provided[name]
        if val is not True:
            raise DevelopmentRefusalError(
                f"Require literal True for {bucket}.{name}, got {val!r}",
                stage="admit",
                field=f"{bucket}.{name}",
            )


def _exact_cents_or_none(amount: Decimal) -> int | None:
    """Return exact integer cents if ``amount`` is an exact multiple of 0.01, else None.

    Uses ``Decimal.as_tuple()`` directly so the check never rounds under the
    ambient Decimal context precision.
    """
    sign, digits, exp = amount.as_tuple()
    if not isinstance(exp, int):
        return None
    if not digits:
        return 0
    # Strip leading zeros before checking fractional digits.
    first_nonzero = next((i for i, d in enumerate(digits) if d != 0), None)
    if first_nonzero is None:
        return 0
    sig = digits[first_nonzero:]
    shift = exp + 2
    if shift < 0:
        frac_len = -shift
        # Any non-zero digit past the hundredths place fails whole-cents.
        if frac_len >= len(sig):
            return None
        if any(d != 0 for d in sig[-frac_len:]):
            return None
        int_digits = sig[:-frac_len]
        cents = 0
        for d in int_digits:
            cents = cents * 10 + d
    else:
        cents = 0
        for d in sig:
            cents = cents * 10 + d
        if shift > 0:
            cents *= 10**shift
    return -cents if sign else cents


def _parse_amount(
    raw: Any,
    *,
    field: str,
    transport_field: str | None = None,
    require_positive: bool = False,
    require_nonnegative: bool = False,
    require_whole_cents: bool = False,
) -> tuple[Decimal, float]:
    if isinstance(raw, bool):
        raise DevelopmentRefusalError(
            f"Boolean is not a valid numeric amount for {field}",
            stage="admit",
            field=field,
        )
    if isinstance(raw, int):
        amount = Decimal(raw)
    elif isinstance(raw, float):
        if not math.isfinite(raw):
            raise DevelopmentRefusalError(
                f"Non-finite amount {raw!r} for {field}",
                stage="admit",
                field=field,
            )
        amount = Decimal(str(raw))
    elif isinstance(raw, Decimal):
        if not raw.is_finite():
            raise DevelopmentRefusalError(
                f"Non-finite Decimal amount {raw!r} for {field}",
                stage="admit",
                field=field,
            )
        amount = raw
    else:
        raise DevelopmentRefusalError(
            f"Expected finite number for {field}, got {type(raw).__name__}",
            stage="admit",
            field=field,
        )

    try:
        as_float = float(amount)
    except OverflowError as exc:
        raise DevelopmentRefusalError(
            f"Amount for {field} overflows finite float",
            stage="admit",
            field=field,
        ) from exc
    if not math.isfinite(as_float):
        raise DevelopmentRefusalError(
            f"Amount for {field} does not convert to a finite float",
            stage="admit",
            field=field,
        )

    if require_positive and amount <= 0:
        raise DevelopmentRefusalError(
            f"Amount for {field} must be strictly positive, got {amount}",
            stage="admit",
            field=field,
        )
    if require_nonnegative and amount < 0:
        raise DevelopmentRefusalError(
            f"Amount for {field} must be nonnegative, got {amount}",
            stage="admit",
            field=field,
        )
    if require_whole_cents and _exact_cents_or_none(amount) is None:
        raise DevelopmentRefusalError(
            f"Amount for {field} must be in whole cents, got {amount}",
            stage="admit",
            field=field,
        )
    # The native input reader parses the shortest decimal spelling of the
    # transport float. Refuse values that would change in that round trip.
    if Decimal(str(as_float)) != amount:
        raise DevelopmentRefusalError(
            f"Amount for {field} cannot round-trip exactly through the decimal input reader",
            stage="admit",
            field=transport_field or field,
        )
    return amount, as_float


def _bind_inputs(
    loaded: LoadedDevelopmentYear,
    status: str,
    logical_assignments: Mapping[str, float],
    allow_nonzero: tuple[str, ...],
    credit_outputs: Mapping[str, str],
) -> PreparedDevelopmentInputs:
    input_nodes = loaded.coverage.get("input_nodes")
    if not isinstance(input_nodes, Mapping):
        raise BindingFailure(
            "Coverage block missing input_nodes mapping",
            stage="prepare",
            field="coverage.input_nodes",
        )

    node_inputs: dict[str, float] = {}
    for logical_name, value in logical_assignments.items():
        node_name = input_nodes.get(logical_name)
        if not isinstance(node_name, str):
            raise BindingFailure(
                f"Logical input {logical_name!r} not mapped in coverage.input_nodes",
                stage="prepare",
                field=logical_name,
            )
        if node_name in node_inputs:
            raise BindingFailure(
                f"Multiple logical inputs map to graph node {node_name!r}",
                stage="prepare",
                field=node_name,
            )
        node_inputs[node_name] = value

    graph_input_names = loaded.graph.input_names()
    graph_input_set = set(graph_input_names)
    if len(graph_input_names) != len(graph_input_set):
        raise BindingFailure(
            "Graph declares duplicate input node names",
            stage="prepare",
            field="graph.inputs",
        )
    if set(node_inputs.keys()) != graph_input_set:
        missing_nodes = sorted(graph_input_set - set(node_inputs.keys()))
        extra_nodes = sorted(set(node_inputs.keys()) - graph_input_set)
        raise BindingFailure(
            f"Prepared inputs do not match graph inputs 1-to-1 "
            f"(missing={missing_nodes}, extra={extra_nodes})",
            stage="prepare",
            field="graph.inputs",
        )

    return PreparedDevelopmentInputs(
        filing_status=status,
        node_inputs=node_inputs,
        allow_nonzero=allow_nonzero,
        credit_outputs=credit_outputs,
    )


def _bound_runtime(loaded, prepared):
    runtime = loaded.graph.runtime(_filing_status_to_runtime(prepared.filing_status))
    for node, value in prepared.node_inputs.items():
        runtime.set(node, value)
    return runtime


def _evaluate_prepared(
    loaded: LoadedDevelopmentYear,
    prepared: PreparedDevelopmentInputs,
    *,
    runtime=None,
    additional_outputs: Mapping[str, str] | None = None,
) -> dict[str, float]:
    """Run one admitted row, checking all graph guards before reading outputs."""
    if runtime is None:
        runtime = _bound_runtime(loaded, prepared)

    require_zero = _require_str_list(
        loaded.coverage.get("require_zero"),
        stage="evaluate",
        field="coverage.require_zero",
    )
    if not set(prepared.allow_nonzero).issubset(require_zero):
        raise DevelopmentRefusalError(
            "Unknown guard exception", stage="evaluate", field="allow_nonzero"
        )
    for guard_node in require_zero:
        try:
            guard_value = runtime.eval(guard_node)
        except Exception as exc:
            raise DevelopmentRefusalError(
                f"Failed to evaluate require_zero node {guard_node!r}: {exc}",
                stage="evaluate",
                field=guard_node,
            ) from exc
        if (
            not isinstance(guard_value, (int, float))
            or isinstance(guard_value, bool)
            or not math.isfinite(guard_value)
        ):
            raise DevelopmentRefusalError(
                f"require_zero node {guard_node!r} evaluated to non-finite {guard_value!r}",
                stage="evaluate",
                field=guard_node,
            )
        if guard_node not in prepared.allow_nonzero and guard_value != 0.0:
            raise DevelopmentRefusalError(
                f"require_zero node {guard_node!r} evaluated to non-zero {guard_value}",
                stage="evaluate",
                field=guard_node,
                condition=guard_node,
            )

    if (
        prepared.check_business_type
        and runtime.eval("us_form_8995_A22") > 0
        and runtime.eval("us_form_8995_L4_positive") > 0
    ):
        raise DevelopmentRefusalError(
            "Supply qbi_is_sstb above the Form 8995 threshold.",
            stage="evaluate",
            field="qbi_is_sstb",
            condition="qbi_is_sstb",
        )
    # Line 17 is half the excess over $5,000 for separate filers.
    # At $3,750 the initial amount is exhausted even if they lived apart.
    # Half of a ten-place AGI has a minimum step of 5e-11, larger than
    # the output float spacing at $3,750 (less than 5e-13).
    if (
        prepared.check_business_schedule_r
        and runtime.eval("us_schedule_r_L17_half") < 3750
        and (
            prepared.node_inputs["us_form_6251_A2i"]
            or prepared.node_inputs["wages_Claimable"]
            or runtime.eval("us_schedule_a_Selected")
        )
    ):
        raise DevelopmentRefusalError(
            "Supply lived_with_spouse for Schedule R eligibility after the SE deduction.",
            stage="evaluate",
            field="lived_with_spouse",
            condition="lived_with_spouse",
        )
    if prepared.check_auto_for_schedule_r and runtime.eval("us_schedule_a_Selected"):
        raise DevelopmentRefusalError(
            "Auto selected Schedule A. Supply lived_with_spouse for Schedule R eligibility.",
            stage="evaluate",
            field="lived_with_spouse",
            condition="lived_with_spouse",
        )

    output_spec = loaded.coverage.get("output")
    if not isinstance(output_spec, Mapping) or not isinstance(
        output_spec.get("node"), str
    ):
        raise DevelopmentRefusalError(
            "Coverage block missing output.node",
            stage="evaluate",
            field="coverage.output",
        )
    return {
        line: _read_output(runtime, node)
        for line, node in {
            **(additional_outputs or {}),
            "L24a": output_spec["node"],
            **prepared.credit_outputs,
        }.items()
    }


def _read_output(runtime: Any, output_node: str) -> float:
    try:
        result = runtime.eval(output_node)
    except Exception as exc:
        raise DevelopmentRefusalError(
            f"Failed to evaluate output node {output_node!r}: {exc}",
            stage="evaluate",
            field=output_node,
        ) from exc
    if (
        not isinstance(result, (int, float))
        or isinstance(result, bool)
        or not math.isfinite(result)
    ):
        raise DevelopmentRefusalError(
            f"Output node {output_node!r} evaluated to non-finite {result!r}",
            stage="evaluate",
            field=output_node,
        )
    return float(result)


def packaged_year():
    """Load the pinned coverage mapping and authenticate its graph digest."""
    folder = Path(__file__).parent
    manifest = folder / "us_tax_graph_2026.manifest.json"
    if (
        hashlib.sha256(manifest.read_bytes()).hexdigest()
        != "2d1e3f5d9586d3683127ea0fd2cd1bfb4498dbc94d543f1758d4ca04bec9ab32"
    ):
        raise DevelopmentRefusalError(
            "Unexpected 2026 coverage manifest", stage="load", field="manifest"
        )
    return load_development_year(2026, development_dir=folder)
