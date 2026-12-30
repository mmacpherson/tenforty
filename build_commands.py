"""setuptools commands that keep OTS files out of the builds that must not carry them.

``OTS_PACKAGES`` are the OTS extensions the package ships. ``OTS_TEST_PACKAGES``
are built only in place, for a development checkout's tests, and never ship:
no wheel or sdist carries them. A graph-only build carries no OTS at all.

Not building an extension is not enough. An earlier build in the same tree
leaves each OTS package's sources (``tenforty/otslib/``) and its compiled
extension (``tenforty/otslib.*``) in ``build_lib``, and wheel assembly copies
``build_lib`` wholesale, so a wheel would ship, advertise and run them. These
commands remove those files at packaging time, whatever the tree's earlier
builds left.

``setup.py`` imports this module, so the sdist ships it (``MANIFEST.in``).
"""

from __future__ import annotations

import shutil
from pathlib import Path

from setuptools.command.build_py import build_py as _build_py
from setuptools.command.install_lib import install_lib as _install_lib

OTS_PACKAGES = ("otslib",)
OTS_TEST_PACKAGES = ("otslib_from2024",)
OTS_MODULES = frozenset(f"tenforty.{package}" for package in OTS_PACKAGES)
ALL_OTS_PACKAGES = OTS_PACKAGES + OTS_TEST_PACKAGES


def purge_ots_artifacts(
    root: str | Path, packages: tuple[str, ...] = ALL_OTS_PACKAGES
) -> list[Path]:
    """Delete these OTS packages' sources and compiled extensions under ``root``.

    ``root`` holds the ``tenforty`` package: a ``build_lib`` or the directory a
    wheel is assembled in. Returns what was removed.
    """
    package = Path(root) / "tenforty"
    removed: list[Path] = []
    for ots_package in packages:
        sources = package / ots_package
        if sources.is_dir():
            shutil.rmtree(sources)
            removed.append(sources)
        for extension in sorted(package.glob(f"{ots_package}.*")):
            extension.unlink()
            removed.append(extension)
    return removed


def _purge_unused_sources(root: str | Path) -> None:
    """Keep stale build trees from contributing sources outside the shipped wrapper."""
    sources = Path(root) / "tenforty" / "otslib"
    if not sources.is_dir():
        return
    wrapper = Path(__file__).parent / "src/tenforty/otslib/ots.pyx"
    declarations = {
        line.split()[1] + ".pxd"
        for line in wrapper.read_text(encoding="utf-8").splitlines()
        if line.startswith("cimport ots_")
    }
    allowed = {"ots.pyx", "ots_amalgamation.cpp", *declarations}
    for path in sources.iterdir():
        if path.is_file() and path.name not in allowed:
            path.unlink()


def graph_only_commands(skip_ots: bool) -> dict[str, type]:
    """Return the ``build_py`` and ``install_lib`` commands for this build mode.

    Every wheel leaves out ``OTS_TEST_PACKAGES``; a graph-only wheel leaves out
    every OTS package.
    """
    unshipped = ALL_OTS_PACKAGES if skip_ots else OTS_TEST_PACKAGES

    class build_py(_build_py):
        """Leave the OTS sources out of a graph-only build.

        Only ``run`` filters, so an sdist still carries the OTS sources.
        """

        def run(self) -> None:
            if skip_ots:
                self.packages = [
                    name for name in self.packages if name not in OTS_MODULES
                ]
                self.package_data = {
                    name: patterns
                    for name, patterns in self.package_data.items()
                    if name not in OTS_MODULES
                }
                self.__dict__.pop("data_files", None)
            super().run()
            if skip_ots:
                purge_ots_artifacts(self.build_lib)

    class install_lib(_install_lib):
        """Copy ``build_lib`` into the wheel without the OTS files it must not carry.

        This runs for every wheel, including ``bdist_wheel --skip-build``, so
        no leftover build state reaches a wheel: never a test-only OTS
        package, and no OTS file at all in a graph-only wheel.
        """

        def run(self) -> None:
            purge_ots_artifacts(self.build_dir, unshipped)
            super().run()
            purge_ots_artifacts(self.install_dir, unshipped)
            if not skip_ots:
                _purge_unused_sources(self.install_dir)

    return {"build_py": build_py, "install_lib": install_lib}
