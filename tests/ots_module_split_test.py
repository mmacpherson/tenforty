"""OTS is compiled into one extension per group of tax years, and they agree.

``ots/amalgamate.py`` splits the tracked releases into the outputs in
``OTS_OUTPUTS``. Each output becomes one extension module. A shipped output's
module is named in the package's generated ``_ots_modules.OTS_MODULE_YEARS``
and its build files; a test-only output's module is named in the tests' OTS
reference map, and only a development checkout builds it. These tests hold the
modules, the maps, the build files and the generator to one another, and check
that every year and form the tracked releases carry is served by exactly one
module.
"""

import importlib
import importlib.machinery
import importlib.util
import re
import sys
from functools import cache
from pathlib import Path

import pytest

try:
    import tomllib
except ModuleNotFoundError:  # pragma: no cover - Python 3.10 compatibility
    import tomli as tomllib

import build_commands
from tenforty import _ots_extension, core
from tenforty._ots_catalog import use_ots_catalog
from tenforty._ots_modules import OTS_MODULE_YEARS
from tests.fixtures.ots_reference import REFERENCE_OTS
from tests.fixtures.ots_reference._ots_modules import (
    OTS_MODULE_YEARS as REFERENCE_MODULE_YEARS,
)

REPO = Path(__file__).resolve().parent.parent
OTS_DIR = REPO / "ots"
TARBALLS = sorted((OTS_DIR / "ots-releases").glob("OpenTaxSolver*.tgz"))

sys.path.insert(0, str(OTS_DIR))
import amalgamate  # noqa: E402

ALL_MODULE_YEARS = OTS_MODULE_YEARS | REFERENCE_MODULE_YEARS
SHIPPED_OUTPUTS = [output for output in amalgamate.OTS_OUTPUTS if output.shipped]
TEST_ONLY_OUTPUTS = [output for output in amalgamate.OTS_OUTPUTS if not output.shipped]


def _module_param(name: str):
    """Return a module case, marking a test-only module as needing the reference."""
    marks = () if name in OTS_MODULE_YEARS else pytest.mark.requires_ots_reference
    return pytest.param(name, id=name, marks=marks)


MODULE_PARAMS = [_module_param(name) for name in ALL_MODULE_YEARS]


@cache
def _release_keys() -> frozenset[tuple[int, str]]:
    """Every (year, form) the tracked releases carry, as the generator names them."""
    keys = set()
    for tarball in TARBALLS:
        groups, _ = amalgamate.process_ots_tarball(str(tarball))
        for outer_ns, source_group in groups.items():
            for inner_ns in source_group:
                form = amalgamate.shorten_inner_ns(inner_ns)
                if form != "routines":
                    keys.add((amalgamate.year_of(outer_ns), form))
    return frozenset(keys)


def _tracked_years() -> set[int]:
    return {int(t.name.removeprefix("OpenTaxSolver")[:4]) for t in TARBALLS}


def test_module_years_are_disjoint_and_cover_every_tracked_year():
    """Each tracked year is in exactly one module, and each module holds a year."""
    held = [year for years in ALL_MODULE_YEARS.values() for year in years]
    assert len(held) == len(set(held))
    assert set(held) == _tracked_years()
    assert all(ALL_MODULE_YEARS.values())


def test_module_map_follows_the_generator_outputs():
    """Each map lists its outputs' modules with exactly the years each holds.

    The package's map names the shipped outputs alone, the reference's map the
    test-only ones.
    """
    assert list(OTS_MODULE_YEARS) == [o.module for o in SHIPPED_OUTPUTS]
    assert list(REFERENCE_MODULE_YEARS) == [o.module for o in TEST_ONLY_OUTPUTS]
    for output in amalgamate.OTS_OUTPUTS:
        assert set(ALL_MODULE_YEARS[output.module]) == {
            year for year in _tracked_years() if output.holds(year)
        }


def test_the_split_year_divides_the_outputs():
    """The shipped output ends the year before ``SPLIT_YEAR``; the test-only starts it."""
    first, second = amalgamate.OTS_OUTPUTS
    assert first.shipped and not second.shipped
    assert max(OTS_MODULE_YEARS[first.module]) < amalgamate.SPLIT_YEAR
    assert min(REFERENCE_MODULE_YEARS[second.module]) == amalgamate.SPLIT_YEAR
    assert first.module == _ots_extension.OTS_MODULE == "tenforty.otslib"
    assert first.amalgamation == "ots_amalgamation.cpp"


def test_build_files_name_every_ots_package():
    """setup.py, the wheel purge, pyproject, MANIFEST.in and .gitignore agree.

    pyproject packages and package data name the shipped modules only; the sdist
    prunes each test-only package's sources.
    """
    assert build_commands.OTS_PACKAGES == tuple(o.package for o in SHIPPED_OUTPUTS)
    assert build_commands.OTS_TEST_PACKAGES == tuple(
        o.package for o in TEST_ONLY_OUTPUTS
    )
    assert build_commands.OTS_MODULES == set(OTS_MODULE_YEARS)
    setuptools = tomllib.loads((REPO / "pyproject.toml").read_text(encoding="utf-8"))[
        "tool"
    ]["setuptools"]
    gitignore = (REPO / ".gitignore").read_text(encoding="utf-8").splitlines()
    manifest = (REPO / "MANIFEST.in").read_text(encoding="utf-8").splitlines()
    for output in SHIPPED_OUTPUTS:
        assert output.module in setuptools["packages"]
        sources = REPO / "src" / "tenforty" / output.package
        binding = (sources / "ots.pyx").read_text(encoding="utf-8")
        declarations = {
            line.split()[1] + ".pxd"
            for line in binding.splitlines()
            if line.startswith("cimport ots_")
        }
        packaged = {
            path.name
            for pattern in setuptools["package-data"][output.module]
            for path in sources.glob(pattern)
        }
        assert packaged == {"ots.pyx", output.amalgamation, *declarations}
    for output in TEST_ONLY_OUTPUTS:
        assert output.module not in setuptools["packages"]
        assert output.module not in setuptools["package-data"]
        assert f"prune src/tenforty/{output.package}" in manifest
    for output in amalgamate.OTS_OUTPUTS:
        assert f"src/tenforty/{output.package}/ots.cpp" in gitignore
        sources = REPO / "src" / "tenforty" / output.package
        assert (sources / "ots.pyx").is_file()
        assert (sources / output.amalgamation).is_file()


@pytest.mark.parametrize("output", amalgamate.OTS_OUTPUTS, ids=lambda o: o.package)
def test_each_binding_dispatches_exactly_its_years(output):
    """Each ``ots.pyx`` dispatches the release keys of its years and no others."""
    binding = (REPO / "src" / "tenforty" / output.package / "ots.pyx").read_text(
        encoding="utf-8"
    )
    dispatched = {
        (int(year), form)
        for year, form in re.findall(r'^    \((\d{4}), "(\w+)"\): \d+,$', binding, re.M)
    }
    assert dispatched == {key for key in _release_keys() if output.holds(key[0])}


def test_ots_module_name_routes_each_year():
    """A held year goes to its module; any other year goes to ``tenforty.otslib``.

    The package holds the shipped years; the tests' reference catalog adds the
    test-only module's years.
    """
    for name, years in OTS_MODULE_YEARS.items():
        for year in years:
            assert _ots_extension.ots_module_name(year) == name
    for year in (1999, 2017, *REFERENCE_OTS.years[-2:], 2099):
        if year not in OTS_MODULE_YEARS[_ots_extension.OTS_MODULE]:
            assert _ots_extension.ots_module_name(year) == "tenforty.otslib"
    with use_ots_catalog(REFERENCE_OTS):
        for name, years in ALL_MODULE_YEARS.items():
            for year in years:
                assert _ots_extension.ots_module_name(year) == name


def test_every_module_must_be_a_compiled_extension(monkeypatch):
    """OTS is installed only when every module is; one missing module means none."""
    real_find_spec = importlib.util.find_spec
    missing = list(OTS_MODULE_YEARS)[-1]

    def find_spec(name, *args, **kwargs):
        if name == missing:
            return importlib.machinery.ModuleSpec(name, None, is_package=True)
        return real_find_spec(name, *args, **kwargs)

    monkeypatch.setattr(_ots_extension.importlib.util, "find_spec", find_spec)
    _ots_extension.ots_extension_installed.cache_clear()
    try:
        assert not _ots_extension.ots_extension_installed()
    finally:
        _ots_extension.ots_extension_installed.cache_clear()


@pytest.mark.requires_ots
@pytest.mark.parametrize("name", MODULE_PARAMS)
def test_each_module_serves_exactly_its_years(name):
    """A compiled module's dispatch table holds its years' release keys, no others."""
    module = importlib.import_module(name)
    assert module.__spec__.origin.endswith(
        tuple(importlib.machinery.EXTENSION_SUFFIXES)
    )
    served = set(module._served_forms())
    years = set(ALL_MODULE_YEARS[name])
    assert {year for year, _ in served} == years
    assert served == {key for key in _release_keys() if key[0] in years}


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_modules_together_serve_every_release_key_once():
    """The compiled modules' dispatch tables are disjoint and cover every key."""
    tables = [
        set(importlib.import_module(name)._served_forms()) for name in ALL_MODULE_YEARS
    ]
    union = set().union(*tables)
    assert sum(len(table) for table in tables) == len(union)
    assert union == _release_keys()


@pytest.mark.requires_ots
@pytest.mark.parametrize("name", MODULE_PARAMS)
def test_the_library_dispatches_each_year_to_its_module(name, monkeypatch):
    """``core.otslib._evaluate_form`` reaches the module holding the year, unchanged."""
    module = importlib.import_module(name)
    calls = []

    def record(*args, **kwargs):
        calls.append((args, kwargs))
        return "recorded"

    monkeypatch.setattr(module, "_evaluate_form", record)
    year = ALL_MODULE_YEARS[name][0]
    with use_ots_catalog(REFERENCE_OTS):
        result = core.otslib._evaluate_form(
            year, "US_1040", "text", fed_form_text="fed", on_error="warn"
        )
    assert result == "recorded"
    assert calls == [
        ((year, "US_1040", "text"), {"fed_form_text": "fed", "on_error": "warn"})
    ]


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("year", "form"),
    [
        (1999, "US_1040"),
        (2023, "INVALID"),
        pytest.param(2025, "INVALID", marks=pytest.mark.requires_ots_reference),
    ],
)
def test_the_library_rejects_unknown_keys_as_each_module_does(year, form):
    """An unknown year or form raises the modules' own ValueError."""
    with (
        use_ots_catalog(REFERENCE_OTS),
        pytest.raises(
            ValueError, match=rf"^Unknown year/form combination: {year}/{form}$"
        ),
    ):
        core.otslib._evaluate_form(year, form, "Title: Test")


@pytest.mark.requires_ots
def test_the_package_rejects_a_year_it_does_not_ship():
    """Outside the tests' catalog a test-only year reaches no compiled module."""
    with pytest.raises(
        ValueError, match=r"^Unknown year/form combination: 2025/US_1040$"
    ):
        core.otslib._evaluate_form(2025, "US_1040", "Title: Test")
