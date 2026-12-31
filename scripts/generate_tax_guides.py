"""Write the package's offline checklists to docs/guides for web readers."""

from pathlib import Path

from tenforty import guide

if __name__ == "__main__":
    root = Path(__file__).resolve().parents[1] / "docs" / "guides"
    root.mkdir(exist_ok=True)
    for year in (2024, 2025):
        for name, state in (("federal", None), ("indiana", "IN")):
            (root / f"{name}-{year}.md").write_text(
                f"{guide(year=year, state=state).full()}\n", encoding="utf-8"
            )
