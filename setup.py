"""Build configuration for tenforty's native extensions (OTS and the graph backend).

Build modes:
- Default: build the shipped OTS Cython extension (``build_commands.OTS_PACKAGES``,
  tax years 2018-2023) and the Rust graph extension. The graph extension is
  required: a build without setuptools-rust or a Rust toolchain fails with an
  explanation instead of installing without it.
- An in-place build of a development checkout (an editable install, or
  ``build_ext --inplace``) also builds the test-only OTS extension
  (``build_commands.OTS_TEST_PACKAGES``, 2024 on) that the tests use as a
  reference for the graph backend. No wheel or sdist carries it.
- TENFORTY_WITHOUT_GRAPH=1: legacy OTS-only build. No graph backend; routing a
  return to the graph backend raises.
- TENFORTY_GRAPH_ONLY=1: skip OTS, graph backend only. A graph-only wheel also
  leaves out the OTS sources, so the installed package has no OTS package
  (``otslib``, ``otslib_from2024``) at all.
- Windows always builds graph-only: OpenTaxSolver does not run reliably there
  (docs/windows-build-research.md), so no Windows build compiles it.

Requiring Rust for a source build is an intermediate measure. The long-term
answer is a prebuilt wheel for every platform, so a source build is only the
fallback for platforms that have no wheel.
"""

import os
import platform
import shutil
import sys

from Cython.Build import cythonize
from setuptools import Extension, setup

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from build_commands import OTS_PACKAGES, OTS_TEST_PACKAGES, graph_only_commands

WITHOUT_GRAPH_ENV = "TENFORTY_WITHOUT_GRAPH"
GRAPH_ONLY_ENV = "TENFORTY_GRAPH_ONLY"
IS_WINDOWS = platform.system() == "Windows"

MISSING_RUST_MESSAGE = f"""
tenforty requires a Rust toolchain to build from source: {{reason}}.

The graph backend is compiled from Rust, and tenforty no longer installs
without it. Either:

  - install Rust (https://rustup.rs) and retry, or
  - set {WITHOUT_GRAPH_ENV}=1 to build the legacy OTS-only package, which has
    no graph backend.

You are building from source because no prebuilt tenforty wheel matches this
platform. Requiring Rust here is an intermediate measure: the long-term answer
is prebuilt wheels for every platform, with a source build only as the
fallback for platforms without one.
"""


class MissingRustToolchainError(RuntimeError):
    """A source build needs Rust for the graph backend and cannot find it."""


def _env_flag(name: str) -> bool:
    return os.environ.get(name, "0") == "1"


def _missing_rust_error(reason: str) -> MissingRustToolchainError:
    return MissingRustToolchainError(MISSING_RUST_MESSAGE.format(reason=reason))


COMPILING_COMMANDS = frozenset(
    {
        "bdist_wheel",
        "build",
        "build_ext",
        "build_rust",
        "develop",
        "editable_wheel",
        "install",
    }
)


IN_PLACE_COMMANDS = frozenset({"develop", "editable_wheel"})


def _builds_in_place() -> bool:
    """Whether this build compiles into the source tree, as a development checkout does."""
    arguments = sys.argv[1:]
    return bool(IN_PLACE_COMMANDS.intersection(arguments)) or (
        "build_ext" in arguments and bool({"--inplace", "-i"}.intersection(arguments))
    )


def _test_packages() -> list[str]:
    """Return the test-only OTS packages to build: in place, if their sources exist."""
    if not _builds_in_place():
        return []
    return [
        package
        for package in OTS_TEST_PACKAGES
        if os.path.isfile(f"src/tenforty/{package}/ots.pyx")
    ]


def _require_rust_toolchain() -> None:
    cargo = os.environ.get("CARGO", "cargo")
    missing = [tool for tool in (cargo, "rustc") if shutil.which(tool) is None]
    if missing:
        raise _missing_rust_error(f"{' and '.join(missing)} not found on PATH")


skip_ots = _env_flag(GRAPH_ONLY_ENV) or IS_WINDOWS
skip_graph = _env_flag(WITHOUT_GRAPH_ENV)

if skip_ots and skip_graph:
    if IS_WINDOWS:
        raise SystemExit(
            f"{WITHOUT_GRAPH_ENV}=1 leaves nothing to build on Windows, which "
            "builds the graph backend only"
        )
    raise SystemExit(
        f"{GRAPH_ONLY_ENV}=1 and {WITHOUT_GRAPH_ENV}=1 together leave nothing to build"
    )

if skip_ots:
    reason = "on Windows" if IS_WINDOWS else f"with {GRAPH_ONLY_ENV}=1"
    print(
        f"tenforty: building {reason} without the OTS extension; "
        "the graph backend only",
        file=sys.stderr,
    )
    cython_extensions = []
else:
    extra_compile_args = ["-O2", "-std=c++17"]

    cython_extensions = [
        Extension(
            f"tenforty.{package}",
            sources=[f"src/tenforty/{package}/ots.pyx"],
            include_dirs=[f"src/tenforty/{package}"],
            language="c++",
            extra_compile_args=extra_compile_args,
        )
        for package in (*OTS_PACKAGES, *_test_packages())
    ]


rust_extensions = []
cmdclass = graph_only_commands(skip_ots)

if not skip_graph:
    try:
        from setuptools_rust import Binding, RustExtension
        from setuptools_rust import build_rust as _build_rust
    except ImportError as exc:
        raise _missing_rust_error("setuptools-rust is not installed") from exc

    if COMPILING_COMMANDS.intersection(sys.argv[1:]):
        _require_rust_toolchain()

    class build_rust(_build_rust):
        """Check for a Rust toolchain before compiling, so the failure explains itself.

        Building an sdist needs no Rust, so the check runs only for commands
        that compile.
        """

        def run(self) -> None:  # noqa: D102
            _require_rust_toolchain()
            super().run()

    rust_extensions = [
        RustExtension(
            "tenforty.graphlib.graphlib",
            path="crates/tenforty-graph/Cargo.toml",
            binding=Binding.PyO3,
            features=["python"],
            debug=False,
            optional=False,
        ),
    ]
    cmdclass["build_rust"] = build_rust

setup(
    ext_modules=cythonize(cython_extensions, language_level="3"),
    rust_extensions=rust_extensions,
    cmdclass=cmdclass,
)
