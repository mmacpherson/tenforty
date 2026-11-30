"""Prevent additions to the unclassified graph inputs on existing forms."""

from __future__ import annotations

import argparse
import json
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
FORMS = Path("src/tenforty/forms")


def new_unclassified(previous: dict, current: dict) -> list[tuple[str, str]]:
    """Find new unclassified (form, line) pairs across a compiler run."""

    def inputs(manifest: dict) -> set[tuple[str, str]]:
        return {
            (row["form"], node)
            for row in manifest["inventory"]
            for node in row["unclassified"]
        }

    return sorted(inputs(current) - inputs(previous))


def main() -> None:
    """Compare committed inventories with the baseline ref supplied by CI."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base")
    args = parser.parse_args()
    baseline = set(
        subprocess.check_output(
            ["git", "ls-tree", "-r", "--name-only", args.base, str(FORMS)],
            cwd=ROOT,
            text=True,
        ).splitlines()
    )
    missing = []
    for path in sorted((ROOT / FORMS).glob("us_tax_graph_*.manifest.json")):
        relative = path.relative_to(ROOT).as_posix()
        if relative not in baseline:
            # A new graph year carries the existing legacy inventory for its
            # new forms. Where the base has any manifest, compare to its latest
            # year so the first year of migration is the only bootstrap.
            old_manifests = sorted(
                name for name in baseline if name.endswith(".manifest.json")
            )
            if not old_manifests:
                continue
            relative = old_manifests[-1]
        previous = subprocess.check_output(
            ["git", "show", f"{args.base}:{relative}"], cwd=ROOT
        )
        for form, node in new_unclassified(
            json.loads(previous), json.loads(path.read_bytes())
        ):
            missing.append(f"{path.name} {form}.{node}")
    if missing:
        raise SystemExit("New graph inputs need declarations:\n" + "\n".join(missing))


if __name__ == "__main__":
    main()
