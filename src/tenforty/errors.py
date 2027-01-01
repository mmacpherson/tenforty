"""Structured graph failures, available even without the graph extension."""

import logging
import math
from collections.abc import Mapping
from types import MappingProxyType

_LOG = logging.getLogger(__name__)

_INPUT = frozenset(
    {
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
        "planning_needs_owner",
        "no_such_input",
        "required_fact",
        "invariant_failed",
        "fact_value_domain",
        "stub_write",
        "unknown_invariant",
        "non_writable_node",
        "discrete_axis",
    }
)
_DOMAIN = frozenset(
    {"float_overflow", "division_by_zero", "cycle", "invariant_integer_domain"}
)
_DIRECTIONAL = frozenset({"unresolved_side", "unresolved_limit"})
_SOLVER = frozenset(
    {
        "no_bracket",
        "no_progress",
        "iteration_limit",
        "bracket_exhausted",
        "replay_mismatch",
    }
)


def _freeze(value):
    if isinstance(value, Mapping):
        if not all(isinstance(key, str) for key in value):
            raise TypeError("error detail keys must be strings")
        return MappingProxyType({key: _freeze(item) for key, item in value.items()})
    if isinstance(value, (list, tuple)):
        return tuple(_freeze(item) for item in value)
    if value is None or isinstance(value, (str, bool)):
        return value
    if isinstance(value, int):
        if abs(value) > (1 << 53) - 1:
            raise TypeError("wide error detail integers must use decimal strings")
        return value
    if isinstance(value, float) and math.isfinite(value):
        if abs(value) > (1 << 53) - 1:
            raise TypeError("wide error detail numbers must use decimal strings")
        return value
    raise TypeError("error details must contain JSON-safe values")


def _thaw(value):
    if isinstance(value, Mapping):
        return {key: _thaw(item) for key, item in value.items()}
    if isinstance(value, tuple):
        return [_thaw(item) for item in value]
    return value


class GraphRuntimeError(ValueError):
    """Base class for structured graph failures."""

    category = "internal"

    def __init__(
        self,
        message,
        *,
        code,
        stage,
        node=None,
        operand=None,
        name=None,
        field=None,
        row=None,
        identifier=None,
        details=None,
    ):
        """Capture immutable error identity and a defensive detail copy."""
        super().__init__(message)
        self._code, self._stage = code, stage
        self._node, self._operand, self._name = node, operand, name
        self._field, self._row, self._identifier = field, row, identifier
        if details is not None and not isinstance(details, Mapping):
            raise TypeError("error details must be a mapping")
        self._details = _freeze({} if details is None else details)

    code = property(lambda self: self._code)
    stage = property(lambda self: self._stage)
    node = property(lambda self: self._node)
    operand = property(lambda self: self._operand)
    name = property(lambda self: self._name)
    field = property(lambda self: self._field)
    row = property(lambda self: self._row)
    identifier = property(
        lambda self: self._identifier or getattr(self, "_public_identifier", None)
    )
    details = property(lambda self: self._details)

    def __str__(self):
        """Append guidance only to the public exception display."""
        message = super().__str__()
        call = getattr(self, "next_call", None)
        return f"{message} Next: {call}" if call else message

    def as_dict(self):
        """Return a fresh JSON-safe description without original exception state."""
        return {
            "category": self.category,
            "code": self.code,
            "stage": self.stage,
            "node": self.node,
            "operand": self.operand,
            "name": self.name,
            "field": self.field,
            "row": self.row,
            "identifier": self._identifier,
            "details": _thaw(self.details),
            "message": super().__str__(),
        }


class GraphInputError(GraphRuntimeError):
    """Invalid graph, source, input, or configuration."""

    category = "input"


class GraphDomainError(GraphRuntimeError):
    """A demanded operation or projection is outside its domain."""

    category = "domain"


class GraphResourceError(GraphRuntimeError):
    """A bounded graph operation exhausted a resource limit."""

    category = "resource"


class GraphDirectionalError(GraphRuntimeError):
    """A required directional side or limit cannot be proved."""

    category = "directional"


class GraphSolverError(GraphRuntimeError):
    """A bounded solver could not complete or verify its search."""

    category = "solver"


def _from_record(record):
    """Build the matching error from an internal structured native record."""
    code = record["code"]
    if code in _INPUT:
        error_type = GraphInputError
    elif code in _DOMAIN:
        error_type = GraphDomainError
    elif code == "resource_limit":
        error_type = GraphResourceError
    elif code in _DIRECTIONAL:
        error_type = GraphDirectionalError
    elif code in _SOLVER:
        error_type = GraphSolverError
    else:
        _LOG.error("Unhandled native graph error variant: %r", code)
        return GraphRuntimeError(
            "An internal graph error occurred.", code="internal_error", stage="internal"
        )
    return error_type(
        record["message"],
        **{
            key: record[key]
            for key in (
                "code",
                "stage",
                "node",
                "operand",
                "name",
                "field",
                "row",
                "identifier",
                "details",
            )
            if key in record
        },
    )
