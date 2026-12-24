"""Install only the complete set of released graphs named by the compiler."""

from __future__ import annotations

import hashlib
import json
from pathlib import Path
from shutil import copyfile

ROOT = Path(__file__).resolve().parents[1]
SPEC = ROOT / "tenforty-spec"


def released_files(index: Path) -> dict[str, int]:
    """Map artifact filenames to the tax year selected by the spec."""
    result = {}
    for year, forms in json.loads(index.read_bytes()):
        if not forms or type(year) is not int:
            raise ValueError("Invalid released year")
        stem = f"us_tax_graph_{year}"
        for name in [*forms, f"{stem}.json", f"{stem}.manifest.json"]:
            if name in result or Path(name).name != name or not name.endswith(".json"):
                raise ValueError(f"Invalid release filename: {name}")
            result[name] = year
    if not result:
        raise ValueError("Empty released year index")
    return result


def sync(dist: Path, target: Path, index: Path) -> None:
    """Validate the complete source and destination before replacing any file."""
    expected = released_files(index)
    actual = {p.name for p in dist.iterdir()}
    if actual != expected.keys():
        raise ValueError(
            f"Unexpected or missing compiler outputs: {sorted(actual ^ expected.keys())}"
        )
    stale = {p.name for p in target.glob("*.json")} - expected.keys()
    if stale:
        raise ValueError(f"Unexpected packaged graphs: {sorted(stale)}")

    for name, year in expected.items():
        path = dist / name
        dest = target / name
        if (
            not path.is_file()
            or path.is_symlink()
            or dest.is_symlink()
            or (dest.exists() and not dest.is_file())
        ):
            raise ValueError(f"Expected regular file: {name}")
        data = json.loads(path.read_bytes())
        if name.endswith(".manifest.json"):
            graph = dist / f"us_tax_graph_{year}.json"
            if (
                data["year"] != year
                or data.get("stage", "released") != "released"
                or data["graph_sha256"]
                != hashlib.sha256(graph.read_bytes()).hexdigest()
            ):
                raise ValueError(f"Invalid release manifest: {name}")
        else:
            form = (
                "resolved"
                if name == f"us_tax_graph_{year}.json"
                else name.removesuffix(f"_{year}.json")
            )
            if (
                data["meta"]["year"] != year
                or data["meta"]["form_id"] != form
                or not data["nodes"]
            ):
                raise ValueError(f"Invalid release graph: {name}")

    for name in expected:
        copyfile(dist / name, target / name)
    print(f"Synced {len(expected)} graphs into {target}")


if __name__ == "__main__":
    sync(SPEC / "dist", ROOT / "src/tenforty/forms", SPEC / "generated/released.json")
