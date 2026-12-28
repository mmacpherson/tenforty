"""Exercise extra household facts and hypothetical state coverage."""

from collections.abc import Mapping
from dataclasses import dataclass
from itertools import product

import polars as pl

from tenforty import UnsupportedReturnError, core, evaluate_return, routing
from tenforty.federal.states import _zero_routes
from tenforty.federal.states import with_state as with_state
from tenforty.models import TaxReturnInput
from tests.development_runner import DevelopmentRefusalError, LoadedDevelopmentYear
from tests.fixtures.development_preparation import (
    _BATCH,
    _CONTROLS,
    SCALAR,
    BatchRefusal,
    Facts,
    _frame_row,
    _prepare,
    _result,
    _rows,
)


def _validate(values):
    core.refuse_aggregate_with_owner_split(values)
    row = TaxReturnInput(**{k: v for k, v in values.items() if k not in _CONTROLS})
    core.require_modeled_special_rate_gains(row)


def _axis(value):
    return value if isinstance(value, list) else [value]


@dataclass(frozen=True)
class PrivateRoutes:
    """Only entries in ready can route privately. None denotes a federal form."""

    loaded: LoadedDevelopmentYear
    ready: Mapping[int, frozenset[str | None]]

    @classmethod
    def from_manifest(cls, loaded):
        """Enable the federal route and verified state declarations for this year."""
        return cls(loaded, {loaded.year: frozenset({None, *_zero_routes(loaded)})})

    def select(self, year, state=None, *, backend="auto", allow_unvalidated=False):
        """Require a ready form before any opt-in to unvalidated calculation."""
        if year != self.loaded.year or (
            self.ready.get(year) == {None} and routing._state_value(state) is None
        ):
            return routing.select_backend(
                backend, year, state, allow_unvalidated=allow_unvalidated
            )
        routing._require_bool_allow_unvalidated(allow_unvalidated)
        if backend not in routing.BACKEND_CHOICES:
            raise ValueError(f"Unknown backend: {backend!r}")
        jurisdiction = routing._state_value(state)
        code = jurisdiction.value if jurisdiction else None
        if backend == "ots":
            raise UnsupportedReturnError(f"OTS has no {year} return")
        forms = self.ready.get(year, frozenset())
        if None not in forms or code not in forms:
            raise UnsupportedReturnError(
                f"No ready {year} return for {code or 'federal'}"
            )
        return "graph"

    def _route(self, year, state, values):
        engine = self.select(
            year,
            state,
            backend=values["backend"],
            allow_unvalidated=values["allow_unvalidated"],
        )
        # Synthetic state readiness exercises selection only. Never evaluate
        # a state request as a federal-only return.
        jurisdiction = routing._state_value(state)
        if (
            year == self.loaded.year
            and jurisdiction
            and jurisdiction.value not in _zero_routes(self.loaded)
        ):
            raise UnsupportedReturnError(
                f"No private state evaluator for {year}/{state}"
            )
        return engine

    def _prepare_row(self, facts, values, supplied):
        # Keep caller amounts for the exact path, including Decimal cents.
        # Routing and failure policy have already consumed their controls.
        prepared = _prepare(
            self.loaded,
            facts,
            dict(
                values,
                state=None,
                backend="graph",
                allow_unvalidated=False,
                on_error="raise",
            ),
            sstb_supplied="qbi_is_sstb" in supplied,
        )

        return with_state(self.loaded, values, prepared)

    def scalar(self, facts: Facts, /, *args, **kwargs):
        """Scalar validation precedes routing, as in core._evaluate_return."""
        bound = SCALAR.bind(*args, **kwargs)
        supplied = frozenset(bound.arguments)
        bound.apply_defaults()
        values = bound.arguments
        year = values["year"]
        if year != self.loaded.year:
            return evaluate_return(*args, **kwargs)
        return _result(self.loaded, self.prepare_scalar(facts, values, supplied))

    def prepare_scalar(self, facts, values, supplied):
        """Share private scalar validation and selection with planning rates."""
        year = values["year"]
        if year != self.loaded.year:
            raise DevelopmentRefusalError(
                "Expected development year", stage="prepare", field="year"
            )
        core.validate_on_error(values["on_error"])
        if values["state_facts"] is not None:
            raise UnsupportedReturnError("Private routing requires no state facts")
        core.warn_legacy_itemized([values["itemized_deductions"]])
        _validate(values)
        engine = self._route(year, values["state"], values)
        core._require_available(engine, [(year, values["state"])])
        return self._prepare_row(facts, values, supplied)

    def batch(self, facts: Facts | list[Facts], /, *args, **kwargs):
        """Route all groups, preflight inputs, then evaluate in expanded order."""
        bound = _BATCH.bind(*args, **kwargs)
        supplied = frozenset(bound.arguments)
        bound.apply_defaults()
        values = bound.arguments
        policy = core.validate_on_error(values["on_error"])
        if values["state_facts"] is not None:
            raise UnsupportedReturnError("Private routing requires no state facts")
        core.FINITE_FLOAT_COLUMNS.validate_python(
            {k: _axis(values[k]) for k in core.TAX_RETURN_FLOAT_FIELDS}
        )
        structured = [
            core._FEDERAL_ITEMIZED.validate_python(x)
            for x in _axis(values["federal_itemized"])
        ]
        legacy = _axis(values["itemized_deductions"])
        if any(x is not None for x in structured) and any(x != 0 for x in legacy):
            raise ValueError("Pass federal_itemized or itemized_deductions, not both")
        core.warn_legacy_itemized(legacy)
        size, iterator = _rows(
            dict(values, backend="graph", allow_unvalidated=False, on_error="raise")
        )
        rows = list(iterator)
        if isinstance(facts, list) and len(facts) != size:
            raise ValueError(f"Expected facts for {size} expanded rows")
        groups = (
            product(_axis(values["year"]), _axis(values["state"]))
            if values["mode"] == "cross"
            else ((r["year"], r["state"]) for r in rows)
        )
        routes = {g: self._route(*g, values) for g in dict.fromkeys(groups)}
        for engine in dict.fromkeys(routes.values()):
            core._require_available(
                engine, [g for g, e in routes.items() if e == engine]
            )
        core._warn_routed(
            core._choice_route(values["backend"], values["allow_unvalidated"]), routes
        )
        # Match core._preflight's two passes. Validate by first-seen group,
        # then check graph support in original row order across both years.
        indices = {g: [] for g in routes}
        for i, row in enumerate(rows):
            indices[row["year"], row["state"]].append(i)
        params = [{k: v for k, v in row.items() if k not in _CONTROLS} for row in rows]
        for (year, _), positions in indices.items():
            for i in positions:
                if year == self.loaded.year:
                    _validate(params[i])
                else:
                    core._batch_row(params[i], supplied)
        prepared = {}
        for i, row in enumerate(rows):
            if row["year"] == self.loaded.year:
                try:
                    prepared[i] = self._prepare_row(
                        facts[i] if isinstance(facts, list) else facts, row, supplied
                    )
                except DevelopmentRefusalError as error:
                    raise BatchRefusal(i, error) from error
            else:
                group = row["year"], row["state"]
                core._preflight(
                    {group: [params[i]]}, routes, {}, {group: [i]}, supplied
                )
        outputs = []
        for i, row in enumerate(rows):
            if i in prepared:
                try:
                    result = _result(self.loaded, prepared[i])
                except DevelopmentRefusalError as error:
                    raise BatchRefusal(i, error) from error
            else:
                result = core._evaluate_row(
                    routes[row["year"], row["state"]], params[i], policy, None, supplied
                )
            outputs.append(_frame_row(row, result))
        return pl.DataFrame(outputs, schema=core.BATCH_SCHEMA)
