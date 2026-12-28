"""Keep the unpublished federal reference aligned with the adapter and its manifest."""

import inspect
import json
import re
from collections import Counter

from scripts.generate_federal_preview import MANIFEST, MARKER, PAGE, render_tables
from tenforty import evaluate_return


def test_federal_preview_coverage_tables():
    """Check the committed tables without rewriting the guide during tests."""
    text = PAGE.read_text(encoding="utf-8")
    assert text.count(MARKER) == 1
    assert text[text.index(MARKER) :] == render_tables(), (
        "Run python scripts/generate_federal_preview.py"
    )

    coverage = json.loads(MANIFEST.read_bytes())["coverage"]
    for name, description in coverage["confirmation_descriptions"].items():
        assert text.count(f"| `{name}` | {description} |") == 1
    for item in coverage["provisional_items"]:
        assert f"[{item['id']}]({item['source']})" in text


def test_federal_preview_inputs():
    """Require one status and explanation for each scalar argument."""
    text = PAGE.read_text(encoding="utf-8").split(MARKER)[0]
    rows = re.findall(
        r"^\| `(\w+)` \| (Computes|Subset|Refused) \| [^|]+ \|$", text, re.M
    )
    assert Counter(name for name, _ in rows) == Counter(
        inspect.signature(evaluate_return).parameters.keys()
    )
