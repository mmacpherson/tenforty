"""Test-only Python runner for development-stage tax years (tenforty-zymk.6).

Loads a development graph and manifest from ``tenforty-spec/development/``,
verifies artifact integrity, admits and prepares raw household requests strictly
from the manifest's ``coverage`` block, and evaluates them through the existing
Rust exact runtime without exposing development years to any public API.
"""

from __future__ import annotations

import hashlib
import json
import math
from collections.abc import Mapping
from dataclasses import dataclass, field
from decimal import Decimal, InvalidOperation
from pathlib import Path
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from tenforty.models import Assumption

REPO_ROOT = Path(__file__).resolve().parents[1]
DEVELOPMENT_DIR = REPO_ROOT / "tenforty-spec" / "development"
EXPECTED_SCHEMA_VERSION = 3


class DevelopmentRefusalError(ValueError):
    """Raised when a development artifact, request, preparation, or check is refused."""

    def __init__(
        self,
        reason: str,
        *,
        stage: str,
        field: str | None = None,
    ) -> None:
        """Record refusal reason, pipeline stage, and optional offending field."""
        super().__init__(reason)
        self.reason = reason
        self.stage = stage
        self.field = field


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
class DevelopmentReturnRequest:
    """Raw household facts for a development-year evaluation."""

    filing_status: str
    route: str
    confirmations: Mapping[str, Any]
    exclusions: Mapping[str, Any]
    w2_boxes: Mapping[str, Mapping[int, Any]]
    spouse_confirmations: Mapping[str, Any] = field(default_factory=dict)
    variant: str | None = None
    variant_amounts: Mapping[str, Mapping[str, Any]] = field(default_factory=dict)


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


@dataclass(frozen=True)
class _ResolvedHouseholdPolicy:
    filing_status: str
    required_route: str
    confirm_true: tuple[str, ...]
    exclude_true: tuple[str, ...]
    spouse_confirm_true: tuple[str, ...]
    required_boxes: tuple[str, ...]
    inactive_boxes_zero: tuple[str, ...]
    inactive_variant_zero: tuple[str, ...]
    required_amounts: dict[str, dict[str, Any]]
    amounts_nonnegative: bool
    amounts_whole_cents: bool
    box1: dict[str, Any]
    box5: dict[str, Any]
    whole_cents: bool
    count_total: Mapping[str, Any] | None = None
    business_owners: dict[str, str] = field(default_factory=dict)
    w2_owners: tuple[str, ...] = ()
    box3_cap: Decimal | None = None
    allow_nonzero: tuple[str, ...] = ()
    credit_outputs: Mapping[str, str] = field(default_factory=dict)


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
    development_dir: Path = DEVELOPMENT_DIR,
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


def _resolve_household_policy(
    household: Mapping[str, Any],
    variant: str | None,
) -> _ResolvedHouseholdPolicy:
    filing_status = household.get("filing_status")
    required_route = household.get("required_route")
    if not isinstance(filing_status, str) or not isinstance(required_route, str):
        raise DevelopmentRefusalError(
            "Household coverage entry missing filing_status or required_route",
            stage="admit",
            field="coverage.households",
        )

    whole_cents = household.get("whole_cents")
    if not isinstance(whole_cents, bool):
        raise DevelopmentRefusalError(
            "Household coverage entry missing boolean whole_cents",
            stage="admit",
            field="coverage.whole_cents",
        )

    box1 = household.get("box1")
    box5 = household.get("box5")
    if not isinstance(box1, dict) or not isinstance(box5, dict):
        raise DevelopmentRefusalError(
            "Household coverage entry missing box1 or box5 bounds",
            stage="admit",
            field="coverage.boxes",
        )

    base_confirm = _require_str_list(
        household.get("confirm_true"), stage="admit", field="confirm_true"
    )
    exclude_true = _require_str_list(
        household.get("exclude_true"), stage="admit", field="exclude_true"
    )
    base_spouse_confirm = _require_str_list(
        household.get("spouse_confirm_true"), stage="admit", field="spouse_confirm_true"
    )
    required_boxes = _require_str_list(
        household.get("required_boxes"), stage="admit", field="required_boxes"
    )
    if not required_boxes:
        raise DevelopmentRefusalError(
            "Base policy requires wage boxes", stage="admit", field="required_boxes"
        )
    inactive_boxes_zero = _require_str_list(
        household.get("inactive_boxes_zero"), stage="admit", field="inactive_boxes_zero"
    )

    # Collect optional variant-inactive zero lists declared on the household
    # keyed by list name (for example `inactive_saver_zero`, `inactive_hsa_zero`),
    # so selecting one variant replaces only the keys it declares and keeps
    # every other variant's inactive inputs zeroed.
    inactive_by_key: dict[str, tuple[str, ...]] = {}
    for key, value in household.items():
        if (
            key.startswith("inactive_")
            and key.endswith("_zero")
            and key != "inactive_boxes_zero"
        ):
            inactive_by_key[key] = _require_str_list(
                value, stage="admit", field=f"coverage.{key}"
            )

    # An explicit choice is mandatory when there is no base path.
    required_variant = household.get("required_variant")
    if required_variant is not None:
        choices = (
            (required_variant,)
            if isinstance(required_variant, str)
            else _require_str_list(
                required_variant, stage="admit", field="coverage.required_variant"
            )
        )
        if not choices or not all(choices):
            raise DevelopmentRefusalError(
                f"Household {filing_status!r} has invalid required_variant {required_variant!r}",
                stage="admit",
                field="coverage.required_variant",
            )
        if variant not in choices:
            raise DevelopmentRefusalError(
                f"Household {filing_status!r} requires variant {required_variant!r}, "
                f"got {variant!r}",
                stage="admit",
                field="variant",
            )

    if variant is None:
        return _ResolvedHouseholdPolicy(
            filing_status=filing_status,
            required_route=required_route,
            confirm_true=base_confirm,
            exclude_true=exclude_true,
            spouse_confirm_true=base_spouse_confirm,
            required_boxes=required_boxes,
            inactive_boxes_zero=inactive_boxes_zero,
            inactive_variant_zero=tuple(
                name for names in inactive_by_key.values() for name in names
            ),
            required_amounts={},
            amounts_nonnegative=True,
            amounts_whole_cents=True,
            box1=box1,
            box5=box5,
            whole_cents=whole_cents,
        )

    if not isinstance(variant, str) or not variant:
        raise DevelopmentRefusalError(
            f"Invalid household variant {variant!r}",
            stage="admit",
            field="variant",
        )
    variant_spec = household.get(variant)
    if not isinstance(variant_spec, Mapping) or "required_amounts" not in variant_spec:
        raise DevelopmentRefusalError(
            f"Household {filing_status!r} does not declare variant {variant!r}",
            stage="admit",
            field="variant",
        )

    if "no_w2" in variant_spec:
        if variant_spec["no_w2"] is not True:
            raise DevelopmentRefusalError(
                "no_w2 must be true when present",
                stage="admit",
                field=f"{variant}.no_w2",
            )
        inactive_boxes_zero += required_boxes
        required_boxes = ()
    if "exclude_true" in variant_spec:
        exclude_true = _require_str_list(
            variant_spec["exclude_true"],
            stage="admit",
            field=f"{variant}.exclude_true",
        )
    box3_cap = None
    business_owners = {}
    w2_owners = ()
    if "box3" in variant_spec:
        rule = variant_spec["box3"]
        bindings = rule.get("owner_from") if isinstance(rule, Mapping) else None
        amounts = variant_spec.get("required_amounts")
        if (
            not isinstance(bindings, Mapping)
            or not bindings
            or not required_boxes
            or not isinstance(amounts, Mapping)
        ):
            raise DevelopmentRefusalError(
                "Invalid box 3 binding", stage="admit", field="box3"
            )
        w2_owners = _require_str_list(
            rule.get("w2_owners"), stage="admit", field="box3.w2_owners"
        )
        if not w2_owners or len(set(w2_owners)) != len(w2_owners):
            raise DevelopmentRefusalError(
                "Invalid wage owners", stage="admit", field="box3"
            )
        for key, source in bindings.items():
            if (
                not isinstance(key, str)
                or not isinstance(source, str)
                or not isinstance(amounts.get(source), Mapping)
            ):
                raise DevelopmentRefusalError(
                    "Missing business owner binding", stage="admit", field="box3"
                )
            owner = amounts[source].get("owner")
            if owner not in ("primary", "spouse") or owner in business_owners.values():
                raise DevelopmentRefusalError(
                    "Invalid business owner", stage="admit", field="box3"
                )
            business_owners[key] = owner
            if owner in w2_owners:
                required_boxes += (key,)
        box3_cap = _decimal_bound(rule.get("box5_cap"), field="box3.box5_cap")
        if box3_cap <= 0:
            raise DevelopmentRefusalError(
                "Invalid box 3 cap", stage="admit", field="box3"
            )
    box5 = variant_spec.get("box5", box5)
    box1 = variant_spec.get("box1", box1)
    whole_cents = variant_spec.get("whole_cents", whole_cents)
    if (
        not isinstance(box1, dict)
        or not isinstance(box5, dict)
        or not isinstance(whole_cents, bool)
    ):
        raise DevelopmentRefusalError(
            f"Invalid variant wage policy for {variant!r}",
            stage="admit",
            field=variant,
        )

    confirm_true = (
        _require_str_list(
            variant_spec["confirm_true"],
            stage="admit",
            field=f"{variant}.confirm_true",
        )
        if "confirm_true" in variant_spec
        else base_confirm
    )
    spouse_confirm_true = (
        _require_str_list(
            variant_spec["spouse_confirm_true"],
            stage="admit",
            field=f"{variant}.spouse_confirm_true",
        )
        if "spouse_confirm_true" in variant_spec
        else base_spouse_confirm
    )

    for key, value in variant_spec.items():
        if key.startswith("inactive_") and key.endswith("_zero"):
            inactive_by_key[key] = _require_str_list(
                value, stage="admit", field=f"{variant}.{key}"
            )
    variant_inactive_zero = tuple(
        name for names in inactive_by_key.values() for name in names
    )

    raw_required_amounts = variant_spec.get("required_amounts", {})
    if not isinstance(raw_required_amounts, Mapping):
        raise DevelopmentRefusalError(
            f"{variant}.required_amounts must be an object",
            stage="admit",
            field=f"{variant}.required_amounts",
        )
    required_amounts: dict[str, dict[str, Any]] = {}
    for logical_name, descriptor in raw_required_amounts.items():
        if (
            not isinstance(logical_name, str)
            or not isinstance(descriptor, Mapping)
            or not isinstance(descriptor.get("owner"), str)
            or not isinstance(descriptor.get("field"), str)
            or not isinstance(descriptor.get("whole_cents", True), bool)
        ):
            raise DevelopmentRefusalError(
                f"Invalid descriptor in {variant}.required_amounts for {logical_name!r}",
                stage="admit",
                field=f"{variant}.required_amounts",
            )
        required_amounts[logical_name] = dict(descriptor)

    amounts_nonnegative = variant_spec.get("amounts_nonnegative", True)
    amounts_whole_cents = variant_spec.get("amounts_whole_cents", True)
    if not isinstance(amounts_nonnegative, bool) or not isinstance(
        amounts_whole_cents, bool
    ):
        raise DevelopmentRefusalError(
            f"{variant} amounts_nonnegative/amounts_whole_cents must be booleans",
            stage="admit",
            field=f"{variant}.amounts",
        )

    return _ResolvedHouseholdPolicy(
        filing_status=filing_status,
        required_route=required_route,
        confirm_true=confirm_true,
        exclude_true=exclude_true,
        spouse_confirm_true=spouse_confirm_true,
        required_boxes=required_boxes,
        inactive_boxes_zero=inactive_boxes_zero,
        inactive_variant_zero=variant_inactive_zero,
        required_amounts=required_amounts,
        amounts_nonnegative=amounts_nonnegative,
        amounts_whole_cents=amounts_whole_cents,
        box1=box1,
        box5=box5,
        whole_cents=whole_cents,
        count_total=variant_spec.get("count_total"),
        business_owners=business_owners,
        w2_owners=w2_owners,
        box3_cap=box3_cap,
        credit_outputs=variant_spec.get("credit_outputs", {}),
        allow_nonzero=_require_str_list(
            variant_spec.get("allow_nonzero", []),
            stage="admit",
            field=f"{variant}.allow_nonzero",
        ),
    )


def _exact_int_or_none(amount: Decimal) -> int | None:
    """Return exact integer if ``amount`` has zero fractional part, else None.

    Uses ``Decimal.as_tuple()`` directly so the check never rounds under the
    ambient Decimal context precision.
    """
    sign, digits, exp = amount.as_tuple()
    if not isinstance(exp, int):
        return None
    if not digits:
        return 0
    first_nonzero = next((i for i, d in enumerate(digits) if d != 0), None)
    if first_nonzero is None:
        return 0
    sig = digits[first_nonzero:]
    if exp < 0:
        frac_len = -exp
        if frac_len >= len(sig) or any(d != 0 for d in sig[-frac_len:]):
            return None
        int_digits = sig[:-frac_len]
        value = 0
        for d in int_digits:
            value = value * 10 + d
    else:
        value = 0
        for d in sig:
            value = value * 10 + d
        if exp > 0:
            value *= 10**exp
    return -value if sign else value


def _check_amount_constraints(
    descriptors: Mapping[str, Mapping[str, Any]], amounts: Mapping[str, Decimal]
) -> None:
    """Check relationships on exact amounts before evaluating the graph."""
    for key, descriptor in descriptors.items():
        value = amounts[key]
        if "require_zero" in descriptor and (
            descriptor["require_zero"] is not True or value != 0
        ):
            raise DevelopmentRefusalError(
                f"Expected zero for {key}", stage="admit", field=key
            )
        if "positive_whole_cents" in descriptor and (
            descriptor["positive_whole_cents"] is not True
            or value <= 0
            or _exact_cents_or_none(value) is None
        ):
            raise DevelopmentRefusalError(
                f"Expected positive whole cents for {key}", stage="admit", field=key
            )
        if "positive_integer_up_to" in descriptor:
            upper = descriptor["positive_integer_up_to"]
            if (
                not isinstance(upper, str)
                or upper not in amounts
                or not 0 < value <= amounts[upper]
                or _exact_int_or_none(value) is None
            ):
                raise DevelopmentRefusalError(
                    f"Expected a positive integer no greater than {upper} for {key}",
                    stage="admit",
                    field=key,
                )


def _check_counts(rule: Any, amounts: Mapping[str, Decimal]) -> None:
    if not isinstance(rule, Mapping):
        raise DevelopmentRefusalError(
            "Invalid count_total policy", stage="admit", field="count_total"
        )
    keys = _require_str_list(rule.get("keys"), stage="admit", field="count_total.keys")
    low = _require_non_bool_int(rule.get("min"), stage="admit", field="count_total.min")
    high = _require_non_bool_int(
        rule.get("max"), stage="admit", field="count_total.max"
    )
    if not keys or len(set(keys)) != len(keys) or not set(keys) <= amounts.keys():
        raise DevelopmentRefusalError(
            "Invalid count_total bindings", stage="admit", field="count_total"
        )
    total = 0
    for key in keys:
        exact_int = _exact_int_or_none(amounts[key])
        if exact_int is None or exact_int < 0:
            raise DevelopmentRefusalError(
                f"Expected a nonnegative integer count for {key!r}, got {amounts[key]}",
                stage="admit",
                field=key,
            )
        total += exact_int
    if not low <= total <= high:
        raise DevelopmentRefusalError(
            f"Count total {total} outside inclusive bounds [{low}, {high}]",
            stage="admit",
            field="count_total",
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


def _decimal_bound(value: Any, *, field: str) -> Decimal:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise DevelopmentRefusalError(
            f"Coverage bound {field} must be numeric",
            stage="admit",
            field=field,
        )
    if isinstance(value, float) and not math.isfinite(value):
        raise DevelopmentRefusalError(
            f"Coverage bound {field} must be finite",
            stage="admit",
            field=field,
        )
    try:
        return Decimal(str(value))
    except InvalidOperation as exc:
        raise DevelopmentRefusalError(
            f"Invalid numeric bound {value!r} for {field}",
            stage="admit",
            field=field,
        ) from exc


def _check_total_bounds(
    amounts: list[Decimal],
    bounds: Mapping[str, Any],
    *,
    field: str,
    whole_cents: bool,
) -> None:
    low = _decimal_bound(bounds.get("total_min_inclusive"), field=f"{field}.min")
    high = _decimal_bound(bounds.get("total_max_inclusive"), field=f"{field}.max")
    if whole_cents:
        cents_list = [_exact_cents_or_none(a) for a in amounts]
        low_cents = _exact_cents_or_none(low)
        high_cents = _exact_cents_or_none(high)
        if (
            any(c is None for c in cents_list)
            or low_cents is None
            or high_cents is None
        ):
            raise DevelopmentRefusalError(
                f"{field} total or bounds are not exact whole cents",
                stage="admit",
                field=field,
            )
        total_cents = sum(c for c in cents_list if c is not None)
        in_range = low_cents <= total_cents <= high_cents
        total_display: Any = Decimal(f"{total_cents}e-2")
    elif len(amounts) == 1:
        total_display = amounts[0]
        in_range = low <= amounts[0] <= high
    else:
        from fractions import Fraction

        total_frac = sum((Fraction(a) for a in amounts), Fraction(0))
        in_range = Fraction(low) <= total_frac <= Fraction(high)
        total_display = float(total_frac)
    if not in_range:
        raise DevelopmentRefusalError(
            f"{field} total {total_display} outside inclusive bounds [{low}, {high}]",
            stage="admit",
            field=field,
        )


def _admit_and_prepare_wage_households(
    loaded: LoadedDevelopmentYear,
    request: DevelopmentReturnRequest,
) -> PreparedDevelopmentInputs:
    coverage = loaded.coverage
    households = coverage.get("households")
    if not isinstance(households, list) or not households:
        raise DevelopmentRefusalError(
            "Coverage block missing non-empty households list",
            stage="admit",
            field="coverage.households",
        )

    matches = [
        entry
        for entry in households
        if isinstance(entry, Mapping)
        and entry.get("filing_status") == request.filing_status
    ]
    if len(matches) != 1:
        raise DevelopmentRefusalError(
            f"Expected exactly 1 household entry for filing_status="
            f"{request.filing_status!r}, found {len(matches)}",
            stage="admit",
            field="filing_status",
        )

    policy = _resolve_household_policy(matches[0], request.variant)

    if policy.credit_outputs:
        if (
            not isinstance(policy.credit_outputs, Mapping)
            or set(policy.credit_outputs) != {"L27a", "L28"}
            or not all(isinstance(n, str) and n for n in policy.credit_outputs.values())
            or policy.allow_nonzero != (coverage.get("eic_floor_guard"),)
            or policy.box3_cap is not None
        ):
            raise DevelopmentRefusalError(
                "Invalid credit output policy", stage="admit", field="credit_outputs"
            )
    elif policy.allow_nonzero and (
        policy.box3_cap is None
        or policy.allow_nonzero != (coverage.get("wage_medicare_guard"),)
    ):
        raise DevelopmentRefusalError(
            "Only the covered-wage variant may allow the wage Medicare subtotal",
            stage="admit",
            field="allow_nonzero",
        )

    if request.route != policy.required_route:
        raise DevelopmentRefusalError(
            f"Require route {policy.required_route!r}, got {request.route!r}",
            stage="admit",
            field="route",
        )

    _check_all_true_flags(
        request.confirmations, policy.confirm_true, bucket="confirmations"
    )
    _check_all_true_flags(request.exclusions, policy.exclude_true, bucket="exclusions")
    _check_all_true_flags(
        request.spouse_confirmations,
        policy.spouse_confirm_true,
        bucket="spouse_confirmations",
    )

    box_descriptors = coverage.get("box_descriptors")
    if not isinstance(box_descriptors, Mapping):
        raise DevelopmentRefusalError(
            "Coverage block missing box_descriptors",
            stage="admit",
            field="coverage.box_descriptors",
        )

    logical_assignments: dict[str, float] = {}
    expected_boxes_by_owner: dict[str, dict[int, str | None]] = {}
    for logical_name in policy.required_boxes:
        descriptor = box_descriptors.get(logical_name)
        if not isinstance(descriptor, Mapping):
            raise DevelopmentRefusalError(
                f"Missing box_descriptor for required box {logical_name!r}",
                stage="admit",
                field=f"box_descriptors.{logical_name}",
            )
        owner = descriptor.get("owner")
        box_num = descriptor.get("box")
        if (
            not isinstance(owner, str)
            or isinstance(box_num, bool)
            or not isinstance(box_num, int)
        ):
            raise DevelopmentRefusalError(
                f"Invalid box_descriptor for {logical_name!r}",
                stage="admit",
                field=f"box_descriptors.{logical_name}",
            )
        if policy.business_owners:
            if box_num == 3:
                if (
                    owner != "business_owner"
                    or logical_name not in policy.business_owners
                ):
                    raise DevelopmentRefusalError(
                        "Box 3 must follow the business owner",
                        stage="admit",
                        field="box3",
                    )
                owner = policy.business_owners[logical_name]
            elif owner not in policy.w2_owners:
                logical_assignments[logical_name] = 0.0
                continue
        owner_boxes = expected_boxes_by_owner.setdefault(owner, {})
        if box_num in owner_boxes:
            raise DevelopmentRefusalError(
                f"Duplicate box_descriptor for ({owner!r}, box {box_num})",
                stage="admit",
                field=f"box_descriptors.{logical_name}",
            )
        owner_boxes[box_num] = logical_name

    if policy.business_owners:
        if set(expected_boxes_by_owner) != set(policy.w2_owners):
            raise DevelopmentRefusalError(
                "Invalid W-2 owner list", stage="admit", field="box3"
            )
        # Validate both covered-wage records. Only the business owner's
        # Social Security wages reduce the Schedule SE wage base.
        for worker, worker_boxes in expected_boxes_by_owner.items():
            if worker not in policy.business_owners.values():
                worker_boxes[3] = None

    if not isinstance(request.w2_boxes, Mapping):
        raise DevelopmentRefusalError(
            "w2_boxes must be a mapping of owner -> {box: amount}",
            stage="admit",
            field="w2_boxes",
        )

    expected_owners = set(expected_boxes_by_owner.keys())
    provided_owners = set(request.w2_boxes.keys())
    missing_owners = sorted(expected_owners - provided_owners)
    if missing_owners:
        raise DevelopmentRefusalError(
            f"Missing W-2 boxes for owner(s): {', '.join(missing_owners)}",
            stage="admit",
            field=f"w2_boxes.{missing_owners[0]}",
        )
    extra_owners = sorted(provided_owners - expected_owners)
    if extra_owners:
        raise DevelopmentRefusalError(
            f"Unexpected W-2 boxes for owner(s): {', '.join(extra_owners)}",
            stage="admit",
            field=f"w2_boxes.{extra_owners[0]}",
        )

    box1_positive = bool(policy.box1.get("positive_per_owner"))
    box5_nonnegative = bool(policy.box5.get("nonnegative_per_owner"))
    box1_amounts: list[Decimal] = []
    box5_amounts: list[Decimal] = []
    wages_by_owner: dict[str, dict[int, Decimal]] = {}

    for owner, expected_boxes in expected_boxes_by_owner.items():
        provided_boxes = request.w2_boxes[owner]
        if not isinstance(provided_boxes, Mapping):
            raise DevelopmentRefusalError(
                f"w2_boxes[{owner!r}] must be a mapping of box number -> amount",
                stage="admit",
                field=f"w2_boxes.{owner}",
            )
        for box_key in provided_boxes:
            if isinstance(box_key, bool) or not isinstance(box_key, int):
                raise DevelopmentRefusalError(
                    f"W-2 box key for {owner!r} must be an integer, got {box_key!r}",
                    stage="admit",
                    field=f"w2_boxes.{owner}",
                )
        expected_nums = set(expected_boxes.keys())
        provided_nums = set(provided_boxes.keys())
        missing_nums = sorted(expected_nums - provided_nums)
        if missing_nums:
            raise DevelopmentRefusalError(
                f"Missing W-2 box {missing_nums[0]} for owner {owner!r}",
                stage="admit",
                field=f"w2_boxes.{owner}.{missing_nums[0]}",
            )
        extra_nums = sorted(provided_nums - expected_nums)
        if extra_nums:
            raise DevelopmentRefusalError(
                f"Unexpected W-2 box {extra_nums[0]} for owner {owner!r}",
                stage="admit",
                field=f"w2_boxes.{owner}.{extra_nums[0]}",
            )

        exact_boxes: dict[int, Decimal] = {}
        for box_num, logical_name in expected_boxes.items():
            field_label = f"w2_boxes.{owner}.{box_num}"
            if box_num == 1:
                amount, as_float = _parse_amount(
                    provided_boxes[box_num],
                    field=field_label,
                    require_positive=box1_positive,
                    require_whole_cents=policy.whole_cents,
                )
                box1_amounts.append(amount)
            elif box_num == 3 and policy.box3_cap is not None:
                amount, as_float = _parse_amount(
                    provided_boxes[box_num],
                    field=field_label,
                    require_nonnegative=True,
                    require_whole_cents=policy.whole_cents,
                )
            elif box_num == 5:
                amount, as_float = _parse_amount(
                    provided_boxes[box_num],
                    field=field_label,
                    require_nonnegative=box5_nonnegative,
                    require_whole_cents=policy.whole_cents,
                )
                box5_amounts.append(amount)
            else:
                raise DevelopmentRefusalError(
                    f"Unsupported W-2 box number {box_num} in coverage",
                    stage="admit",
                    field=field_label,
                )
            exact_boxes[box_num] = amount
            if logical_name is not None:
                logical_assignments[logical_name] = as_float

        wages_by_owner[owner] = exact_boxes
        if policy.box3_cap is not None:
            if set(exact_boxes) != {1, 3, 5} or exact_boxes[3] != min(
                exact_boxes[5], policy.box3_cap
            ):
                raise DevelopmentRefusalError(
                    "Box 3 must equal covered Medicare wages up to the Social Security wage base",
                    stage="admit",
                    field=f"w2_boxes.{owner}.3",
                )
            if (
                policy.box5.get("at_least_box1") is not True
                or exact_boxes[5] < exact_boxes[1]
            ):
                raise DevelopmentRefusalError(
                    "Box 5 must cover box 1 in this household",
                    stage="admit",
                    field=f"w2_boxes.{owner}.5",
                )

    if policy.required_boxes:
        _check_total_bounds(
            box1_amounts, policy.box1, field="box1", whole_cents=policy.whole_cents
        )
        _check_total_bounds(
            box5_amounts, policy.box5, field="box5", whole_cents=policy.whole_cents
        )

    # Optional variant amounts (e.g. Form 8880 saver_credit required_amounts).
    if not isinstance(request.variant_amounts, Mapping):
        raise DevelopmentRefusalError(
            "variant_amounts must be a mapping of owner -> {field: amount}",
            stage="admit",
            field="variant_amounts",
        )
    if not policy.required_amounts:
        if request.variant_amounts:
            raise DevelopmentRefusalError(
                "variant_amounts supplied without a variant declaring required_amounts",
                stage="admit",
                field="variant_amounts",
            )
        if policy.count_total is not None:
            _check_counts(policy.count_total, {})
    else:
        expected_var_by_owner: dict[str, dict[str, str]] = {}
        for logical_name, descriptor in policy.required_amounts.items():
            owner = descriptor["owner"]
            field_name = descriptor["field"]
            owner_fields = expected_var_by_owner.setdefault(owner, {})
            if field_name in owner_fields:
                raise DevelopmentRefusalError(
                    f"Duplicate required_amounts entry for ({owner!r}, {field_name!r})",
                    stage="admit",
                    field=f"variant_amounts.{owner}.{field_name}",
                )
            owner_fields[field_name] = logical_name

        missing_var_owners = sorted(
            set(expected_var_by_owner.keys()) - set(request.variant_amounts.keys())
        )
        if missing_var_owners:
            raise DevelopmentRefusalError(
                f"Missing variant_amounts for owner(s): {', '.join(missing_var_owners)}",
                stage="admit",
                field=f"variant_amounts.{missing_var_owners[0]}",
            )
        extra_var_owners = sorted(
            set(request.variant_amounts.keys()) - set(expected_var_by_owner.keys())
        )
        if extra_var_owners:
            raise DevelopmentRefusalError(
                f"Unexpected variant_amounts for owner(s): {', '.join(extra_var_owners)}",
                stage="admit",
                field=f"variant_amounts.{extra_var_owners[0]}",
            )

        exact_variant_amounts: dict[str, Decimal] = {}
        for owner, expected_fields in expected_var_by_owner.items():
            provided_fields = request.variant_amounts[owner]
            if not isinstance(provided_fields, Mapping):
                raise DevelopmentRefusalError(
                    f"variant_amounts[{owner!r}] must be a mapping",
                    stage="admit",
                    field=f"variant_amounts.{owner}",
                )
            missing_f = sorted(
                set(expected_fields.keys()) - set(provided_fields.keys())
            )
            if missing_f:
                raise DevelopmentRefusalError(
                    f"Missing variant amount {owner}.{missing_f[0]}",
                    stage="admit",
                    field=f"variant_amounts.{owner}.{missing_f[0]}",
                )
            extra_f = sorted(set(provided_fields.keys()) - set(expected_fields.keys()))
            if extra_f:
                raise DevelopmentRefusalError(
                    f"Unexpected variant amount {owner}.{extra_f[0]}",
                    stage="admit",
                    field=f"variant_amounts.{owner}.{extra_f[0]}",
                )
            for field_name, logical_name in expected_fields.items():
                amount, as_float = _parse_amount(
                    provided_fields[field_name],
                    field=f"variant_amounts.{owner}.{field_name}",
                    transport_field=logical_name,
                    require_nonnegative=policy.amounts_nonnegative,
                    require_whole_cents=policy.required_amounts[logical_name].get(
                        "whole_cents", policy.amounts_whole_cents
                    ),
                )
                if logical_name in logical_assignments:
                    raise DevelopmentRefusalError(
                        f"Duplicate logical input assignment for {logical_name!r}",
                        stage="prepare",
                        field=logical_name,
                    )
                logical_assignments[logical_name] = as_float
                exact_variant_amounts[logical_name] = amount

        if policy.count_total is not None:
            _check_counts(policy.count_total, exact_variant_amounts)
        _check_amount_constraints(policy.required_amounts, exact_variant_amounts)
        for key, descriptor in policy.required_amounts.items():
            if "equal_wage_boxes_rate_bps" in descriptor:
                rate = descriptor["equal_wage_boxes_rate_bps"]
                boxes = wages_by_owner.get(descriptor["owner"], {})
                # Round each owner's stipulated annual payroll once, half up.
                # Integer cents keep this independent of Decimal context.
                wages = _exact_cents_or_none(boxes[5]) if 5 in boxes else None
                if (
                    type(rate) is not int
                    or not 0 < rate <= 10_000
                    or wages is None
                    or boxes.get(1) != boxes[5]
                    or _exact_cents_or_none(exact_variant_amounts[key])
                    != (wages * rate + 5_000) // 10_000
                ):
                    raise DevelopmentRefusalError(
                        "Expected equal wage boxes and matching payroll withholding",
                        stage="admit",
                        field=key,
                    )
            if "equals_box1_total" in descriptor:
                from fractions import Fraction

                if descriptor["equals_box1_total"] is not True or Fraction(
                    exact_variant_amounts[key]
                ) != sum(map(Fraction, box1_amounts)):
                    raise DevelopmentRefusalError(
                        "Expected total box 1 wages", stage="admit", field=key
                    )

    # Zero-fill declared inactive boxes, inactive variant inputs, and excluded inputs.
    excluded_inputs_zero = _require_str_list(
        coverage.get("excluded_inputs_zero"),
        stage="prepare",
        field="coverage.excluded_inputs_zero",
    )
    for zero_name in (
        *policy.inactive_boxes_zero,
        *policy.inactive_variant_zero,
        *excluded_inputs_zero,
    ):
        if zero_name in logical_assignments:
            raise DevelopmentRefusalError(
                f"Logical input {zero_name!r} both supplied and declared zero",
                stage="prepare",
                field=zero_name,
            )
        logical_assignments[zero_name] = 0.0

    return _bind_inputs(
        loaded,
        policy.filing_status,
        logical_assignments,
        policy.allow_nonzero,
        policy.credit_outputs,
    )


def _bind_inputs(
    loaded: LoadedDevelopmentYear,
    status: str,
    logical_assignments: Mapping[str, float],
    allow_nonzero: tuple[str, ...],
    credit_outputs: Mapping[str, str],
) -> PreparedDevelopmentInputs:
    input_nodes = loaded.coverage.get("input_nodes")
    if not isinstance(input_nodes, Mapping):
        raise DevelopmentRefusalError(
            "Coverage block missing input_nodes mapping",
            stage="prepare",
            field="coverage.input_nodes",
        )

    node_inputs: dict[str, float] = {}
    for logical_name, value in logical_assignments.items():
        node_name = input_nodes.get(logical_name)
        if not isinstance(node_name, str):
            raise DevelopmentRefusalError(
                f"Logical input {logical_name!r} not mapped in coverage.input_nodes",
                stage="prepare",
                field=logical_name,
            )
        if node_name in node_inputs:
            raise DevelopmentRefusalError(
                f"Multiple logical inputs map to graph node {node_name!r}",
                stage="prepare",
                field=node_name,
            )
        node_inputs[node_name] = value

    graph_input_names = loaded.graph.input_names()
    graph_input_set = set(graph_input_names)
    if len(graph_input_names) != len(graph_input_set):
        raise DevelopmentRefusalError(
            "Graph declares duplicate input node names",
            stage="prepare",
            field="graph.inputs",
        )
    if set(node_inputs.keys()) != graph_input_set:
        missing_nodes = sorted(graph_input_set - set(node_inputs.keys()))
        extra_nodes = sorted(set(node_inputs.keys()) - graph_input_set)
        raise DevelopmentRefusalError(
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


def admit_and_prepare(
    loaded: LoadedDevelopmentYear,
    request: DevelopmentReturnRequest,
) -> PreparedDevelopmentInputs:
    """Admit and prepare a raw request according to ``loaded.coverage['kind']``."""
    kind = loaded.coverage.get("kind")
    if kind == "wage_households":
        return _admit_and_prepare_wage_households(loaded, request)
    raise DevelopmentRefusalError(
        f"Unsupported coverage kind {kind!r}",
        stage="admit",
        field="coverage.kind",
    )


def evaluate_development_return(
    loaded: LoadedDevelopmentYear,
    request: DevelopmentReturnRequest,
) -> float:
    """Return total tax before refundable credits."""
    return evaluate_development_lines(loaded, request)["L24a"]


def evaluate_development_lines(
    loaded: LoadedDevelopmentYear, request: DevelopmentReturnRequest
) -> dict[str, float]:
    """Return total tax and only the credit lines declared for this request."""
    return _evaluate_prepared(loaded, admit_and_prepare(loaded, request))


def _evaluate_prepared(
    loaded: LoadedDevelopmentYear,
    prepared: PreparedDevelopmentInputs,
    *,
    additional_outputs: Mapping[str, str] | None = None,
) -> dict[str, float]:
    """Run one admitted row, checking all graph guards before reading outputs."""
    runtime_status = _filing_status_to_runtime(prepared.filing_status)
    runtime = loaded.graph.runtime(runtime_status)
    for node_name, value in prepared.node_inputs.items():
        runtime.set(node_name, value)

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
        )
    if prepared.check_auto_for_schedule_r and runtime.eval("us_schedule_a_Selected"):
        raise DevelopmentRefusalError(
            "Auto selected Schedule A. Supply lived_with_spouse for Schedule R eligibility.",
            stage="evaluate",
            field="lived_with_spouse",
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
