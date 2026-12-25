"""The OTS tax years a call can run, with the templates and maps that run them.

``SHIPPED_OTS`` is what this package carries: the years compiled into
``tenforty.otslib`` (``_ots_modules.OTS_MODULE_YEARS``), their form templates
and tenforty's maps onto them. Every OTS evaluation reads the active catalog
through ``ots_catalog()``, which is ``SHIPPED_OTS`` unless a caller runs a block
under ``use_ots_catalog``. The test suite does that to run OTS for tax years
the package does not ship, as a reference for the graph backend
(``tests/fixtures/ots_reference``).
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import dataclass, field
from types import MappingProxyType

from ._ots_modules import OTS_MODULE_YEARS
from .models import (
    NATURAL_FORM_CONFIG,
    OTS_FORM_CONFIG,
    SUBORDINATE_FORM_CONFIG,
    NaturalFormMapping,
    OTSForm,
    OTSState,
    SubordinateFormConfig,
)


@dataclass(frozen=True)
class OtsCatalog:
    """The OTS years one evaluation can run, and everything that maps them.

    ``module_years`` names each compiled extension module and the years it
    holds. ``forms`` are the generated templates, ``natural`` and
    ``subordinate`` tenforty's maps onto them, ``qbi_thresholds`` the Form
    8995-A phase-in thresholds by year, and ``refused_returns`` the returns OTS
    covers but computes wrongly for every caller, with the reason each is
    refused.
    """

    module_years: Mapping[str, tuple[int, ...]]
    forms: Mapping[tuple[int, str], OTSForm]
    natural: Mapping[tuple[int, str], NaturalFormMapping]
    subordinate: Mapping[int, list[SubordinateFormConfig]]
    qbi_thresholds: Mapping[int, Mapping[str, float]] = field(default_factory=dict)
    refused_returns: Mapping[tuple[OTSState, int], str] = field(default_factory=dict)

    @property
    def years(self) -> tuple[int, ...]:
        """The tax years with a federal return, in order."""
        return tuple(
            sorted({year for (year, form_id) in self.natural if form_id == "US_1040"})
        )

    def module_name(self, year: int) -> str | None:
        """Name the extension module that holds ``year``, or None if none does."""
        for name, years in self.module_years.items():
            if year in years:
                return name
        return None

    def extended(self, other: OtsCatalog) -> OtsCatalog:
        """Return this catalog with ``other``'s years added; a shared key is an error."""
        return OtsCatalog(
            module_years=_merged(self.module_years, other.module_years),
            forms=_merged(self.forms, other.forms),
            natural=_merged(self.natural, other.natural),
            subordinate=_merged(self.subordinate, other.subordinate),
            qbi_thresholds=_merged(self.qbi_thresholds, other.qbi_thresholds),
            refused_returns=_merged(self.refused_returns, other.refused_returns),
        )


def _merged(first: Mapping, second: Mapping) -> Mapping:
    shared = set(first) & set(second)
    if shared:
        raise ValueError(f"both OTS catalogs define {sorted(map(str, shared))}")
    return MappingProxyType({**first, **second})


SHIPPED_OTS = OtsCatalog(
    module_years=MappingProxyType(dict(OTS_MODULE_YEARS)),
    forms=MappingProxyType(OTS_FORM_CONFIG),
    natural=MappingProxyType(NATURAL_FORM_CONFIG),
    subordinate=MappingProxyType(SUBORDINATE_FORM_CONFIG),
)

_ACTIVE: ContextVar[OtsCatalog] = ContextVar(
    "tenforty_ots_catalog", default=SHIPPED_OTS
)


def ots_catalog() -> OtsCatalog:
    """Return the catalog OTS evaluation reads in this context."""
    return _ACTIVE.get()


@contextmanager
def use_ots_catalog(catalog: OtsCatalog) -> Iterator[OtsCatalog]:
    """Run the block with ``catalog`` as the active OTS catalog."""
    token = _ACTIVE.set(catalog)
    try:
        yield catalog
    finally:
        _ACTIVE.reset(token)
