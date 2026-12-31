"""Check actual Python distributions against the compiler's release index."""

import sys
import tarfile
import zipfile
from pathlib import Path, PurePosixPath

if __package__:
    from .forms_sync import SPEC, released_files
else:
    from forms_sync import SPEC, released_files


FEDERAL_FILES = ("us_tax_graph_2026.json", "us_tax_graph_2026.manifest.json")
ADAPTER = "crates/tenforty-graph/src/exact_runtime/solver/development.rs"


def _check_ots_files(names: list[str]) -> None:
    """Check OTS data against the 2018-2023 imports, including old build leftovers."""
    wrapper = SPEC.parent / "src/tenforty/otslib/ots.pyx"
    allowed = {"ots.pyx", "ots_amalgamation.cpp"}
    for line in wrapper.read_text(encoding="utf-8").splitlines():
        if line.startswith("cimport ots_"):
            module = line.split()[1]
            if 2018 <= int(module.split("_")[1]) <= 2023:
                allowed.add(module + ".pxd")
    shipped = set()
    for name in names:
        member = PurePosixPath(name)
        if any(part.startswith("otslib_from") for part in member.parts):
            raise ValueError(f"Unexpected OTS file: {name}")
        if "otslib" in member.parts[:-1] or (
            member.name.startswith("ots_") and member.name[4:8].isdigit()
        ):
            if member.parent.name != "otslib" or member.name not in allowed:
                raise ValueError(f"Unexpected OTS file: {name}")
            shipped.add(member.name)
    if shipped and shipped != allowed:
        raise ValueError(f"Missing OTS sources: {sorted(allowed - shipped)}")


def check_archive(path: Path) -> None:
    """Require exactly the released JSON assets in the package, with no dev copies."""
    dist_info = None
    if path.suffix == ".whl":
        # Wheel filenames begin with distribution-version before the build or tags.
        fields = path.stem.split("-", 2)
        if len(fields) == 3:
            dist_info = f"{fields[0]}-{fields[1]}.dist-info"
        with zipfile.ZipFile(path) as wheel:
            names = wheel.namelist()
        prefix = "tenforty/forms/"
    else:
        with tarfile.open(path) as sdist:
            names = sdist.getnames()
        prefix = f"{path.name.removesuffix('.tar.gz')}/src/tenforty/forms/"
    _check_ots_files(names)
    wanted = {
        prefix + name for name in released_files(SPEC / "generated/released.json")
    }
    federal = {
        prefix.removesuffix("forms/") + "federal/" + name for name in FEDERAL_FILES
    }
    wanted.update(federal)
    found = set()
    for name in names:
        member = PurePosixPath(name)
        parts = member.parts if path.suffix == ".whl" else member.parts[1:]
        year_parts = parts[1:] if parts and parts[0] == dist_info else parts
        if (
            {"tenforty-spec", "development", "fixtures", "tests"}.intersection(parts)
            or (name not in federal and any("2026" in part for part in year_parts))
            or (
                name.endswith("/solver/development.rs")
                and (path.suffix == ".whl" or "/".join(parts) != ADAPTER)
            )
            or member.suffix == ".csv"
            or member.name in {"__main__.py", "entry_points.txt"}
        ):
            raise ValueError(f"Unexpected development or CLI file in {path}: {name}")
        if member.suffix == ".json":
            if name in found:
                raise ValueError(f"Duplicate form in {path}: {name}")
            found.add(name)
    if found != wanted:
        raise ValueError(
            f"Unexpected or missing graphs in {path}: {sorted(found ^ wanted)}"
        )


def check_payloads(path: Path) -> None:
    """Check real distribution contents, including renamed graphs and native code."""
    source = path.suffix != ".whl"
    rust = "crates/tenforty-graph/src/"
    expected = (
        {
            rust + "python.rs": {"_decision_trace"},
            rust + "python_exact.rs": {
                "_decision_trace",
                "_planning_rate",
                "_planning_rates",
                "_solve_2026",
            },
            ADAPTER: {"us_schedule_1_FirstBusiness"},
            rust + "decisions.rs": {"planning_sum"},
        }
        if source
        else {
            "graphlib": {
                "_decision_trace",
                "_planning_rate",
                "_planning_rates",
                "_solve_2026",
            }
        }
    )
    start = ("src/" if source else "") + "tenforty/AGENTS_START_HERE.md"
    inventory = {}
    expected[start] = True

    def check(name: str, data: bytes) -> None:
        if name == start and data.strip():
            inventory[start] = True
        member = PurePosixPath(name)
        if member.suffix == ".json":
            if member.name in FEDERAL_FILES:
                if data != (SPEC / "development" / member.name).read_bytes():
                    raise ValueError(f"Wrong federal bytes in {path}: {name}")
                return
            released = SPEC.parent / "src/tenforty/forms" / member.name
            if data != released.read_bytes():
                raise ValueError(f"Wrong released bytes in {path}: {name}")
        if name == "src/tenforty.egg-info/SOURCES.txt" or name.endswith(
            ".dist-info/RECORD"
        ):
            for filename in FEDERAL_FILES:
                data = data.replace(f"tenforty/federal/{filename}".encode(), b"")
        extension = (
            not source
            and member.parent == PurePosixPath("tenforty/graphlib")
            and member.suffix in {".so", ".pyd"}
        )
        if source and name == ADAPTER and b"us_schedule_1_FirstBusiness" in data:
            inventory[name] = {"us_schedule_1_FirstBusiness"}
        federal = name.startswith(("src/tenforty/federal/", "tenforty/federal/"))
        if (
            not federal
            and any(
                marker in data
                for marker in (
                    b"us_tax_graph_2026",
                    b"wages_Claimable",
                )
            )
        ) or (
            not extension
            and (
                (
                    b"us_schedule_1_FirstBusiness" in data
                    and not federal
                    and not (source and name == ADAPTER)
                )
                or (
                    b"_solve_2026" in data
                    and not (source and name == rust + "python_exact.rs")
                )
            )
        ):
            raise ValueError(f"Development payload in {path}: {name}")
        if source and name.startswith(rust):
            keys = (
                "_decision_trace",
                "_planning_rate",
                "_planning_rates",
                "_solve_2026",
                "planning_sum",
            )
            methods = {key for key in keys if f"fn {key}(".encode() in data}
            if methods:
                inventory[name] = methods
        if extension:
            if "graphlib" in inventory:
                raise ValueError(f"Duplicate graph extension in {path}")
            inventory["graphlib"] = {
                method for method in expected["graphlib"] if method.encode() in data
            }

    if source:
        with tarfile.open(path) as archive:
            for entry in archive:
                if entry.isfile():
                    stream = archive.extractfile(entry)
                    if stream is None:
                        raise ValueError(f"Unreadable source member {entry.name}")
                    check(entry.name.split("/", 1)[-1], stream.read())
    else:
        with zipfile.ZipFile(path) as wheel:
            for member in wheel.infolist():
                check(member.filename, wheel.read(member))
    if inventory != expected:
        raise ValueError(f"Unexpected private engine inventory in {path}: {inventory}")


if __name__ == "__main__":
    for archive in sys.argv[1:]:
        check_archive(Path(archive))
        check_payloads(Path(archive))
