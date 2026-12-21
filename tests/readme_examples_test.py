"""Every Python block in README.md and the example docs runs and matches.

This is a documentation check, not tax evidence: it pins what each document
shows to what the code returns, so the two cannot drift. The documents are
README.md and the docs/ pages its examples link to (``DOCUMENTS``). Shown
outputs are marked with an HTML comment directly above them:

- ``<!-- readme-output: value -->`` above a Python literal: the value of the
  last expression of the preceding code block.
- ``<!-- readme-output: table -->`` above a Markdown table: the polars frame
  that block evaluates to, compared at the precision each cell shows.

The blocks of each document run in order in one namespace, as a reader
running them would. A block that ends in a seaborn plot is rendered, so a plot
that cannot draw fails here.
"""

import ast
import math
import pathlib
import re
import warnings

import matplotlib
import polars as pl
import pytest
import seaborn.objects as so

from tests.fixtures.readme_links import link_targets

ROOT = pathlib.Path(__file__).parent.parent
README = ROOT / "README.md"
FENCE = re.compile(r"^``` ?(\w*)\s*$")
MARKER = re.compile(r"^<!-- readme-output: (value|table) -->$")
IMAGE = re.compile(r"!\[[^\]]*\]\(([^)]+)\)")


def _segments(document: pathlib.Path) -> list[tuple[str, str]]:
    """Split a document into (kind, text): python, value, table or image."""
    lines = document.read_text(encoding="utf-8").splitlines()
    segments: list[tuple[str, str]] = []
    pending: str | None = None
    index = 0
    while index < len(lines):
        line = lines[index]
        marker = MARKER.match(line)
        fence = FENCE.match(line)
        if marker:
            pending = marker.group(1)
        elif fence:
            language = fence.group(1)
            end = index + 1
            while not lines[end].startswith("```"):
                end += 1
            body = "\n".join(lines[index + 1 : end])
            if pending == "value":
                segments.append(("value", body))
            elif language == "python":
                segments.append(("python", body))
            pending = None
            index = end
        elif pending == "table" and line.startswith("|"):
            end = index
            while end < len(lines) and lines[end].startswith("|"):
                end += 1
            segments.append(("table", "\n".join(lines[index:end])))
            pending = None
            index = end - 1
        else:
            for target in IMAGE.findall(line):
                segments.append(("image", target))
        index += 1
    return segments


def _run(source: str, namespace: dict, document: pathlib.Path) -> object:
    """Execute a block; return the value of its last expression, if any."""
    tree = ast.parse(source)
    last = tree.body[-1] if tree.body and isinstance(tree.body[-1], ast.Expr) else None
    if last is not None:
        tree.body = tree.body[:-1]
    exec(compile(tree, str(document), "exec"), namespace)
    if last is None:
        return None
    return eval(compile(ast.Expression(last.value), str(document), "eval"), namespace)


def _parse_table(text: str) -> tuple[list[str], list[list[str]]]:
    rows = [
        [cell.strip() for cell in line.strip().strip("|").split("|")]
        for line in text.splitlines()
    ]
    return rows[0], rows[2:]


def _assert_cell_matches(shown: str, actual: object, where: str) -> None:
    decimals = len(shown.split(".")[1]) if "." in shown else 0
    assert actual is not None, where
    assert not math.isnan(actual), where
    assert abs(float(shown) - actual) <= 0.5 * 10**-decimals + 1e-9, (
        where,
        shown,
        actual,
    )


def _assert_table_matches(text: str, frame: object, block: int) -> None:
    assert isinstance(frame, pl.DataFrame), f"table after block {block}"
    header, rows = _parse_table(text)
    assert header == frame.columns, (header, frame.columns)
    assert len(rows) == frame.height, (len(rows), frame.height)
    for row_index, (shown_row, actual_row) in enumerate(
        zip(rows, frame.iter_rows(), strict=True)
    ):
        for column, shown, actual in zip(header, shown_row, actual_row, strict=True):
            _assert_cell_matches(shown, actual, f"row {row_index} {column}")


def _assert_value_matches(text: str, actual: object, block: int) -> None:
    shown = ast.literal_eval(text)
    assert actual == shown, f"value after block {block}"


# Each document whose Python blocks run here, with the blocks (numbered from 1
# within the document) that need OTS: on a graph-only installation they refuse
# with BackendUnavailableError and every other block must compute and match.
# The README's examples are all 2025 returns that are federal-only or in graph
# scope, so none needs OTS. The federal-tax-over-time plot spans 2018-2025, and
# the backends page requests backend="ots" explicitly.
DOCUMENTS: dict[str, frozenset[int]] = {
    "README.md": frozenset(),
    "docs/examples.md": frozenset({2}),
    "docs/backends.md": frozenset({2}),
    "docs/api-reference.md": frozenset(),
}

# Shown outputs each document must keep, so a marker that stops parsing fails.
MIN_SHOWN_OUTPUTS = {"README.md": 2}

# Plots each document must keep, so an image that stops parsing fails.
MIN_IMAGES = {"docs/examples.md": 4}


REPOSITORY = "https://github.com/mmacpherson/tenforty/blob/main/"


def test_readme_links_resolve_in_this_repository():
    """README links work on PyPI too: absolute, to files that exist here."""
    targets, undefined = link_targets(README.read_text(encoding="utf-8"))
    assert not undefined, f"README.md uses undefined link labels {undefined}"
    relative = [t for t in targets if not t.startswith(("http", "#", "mailto:"))]
    assert not relative, f"use {REPOSITORY}<path> for {relative}"
    paths = [t.removeprefix(REPOSITORY).split("#")[0] for t in targets]
    repository_paths = [p for p, t in zip(paths, targets, strict=True) if t != p]
    assert len(repository_paths) >= 20
    missing = [p for p in repository_paths if not (ROOT / p).exists()]
    assert not missing, missing


def test_readme_has_examples_and_shown_outputs():
    """Guard: the parser finds the README's code and its marked outputs."""
    kinds = [kind for kind, _ in _segments(README)]
    assert kinds.count("python") >= 8
    assert kinds.count("value") >= 1
    assert kinds.count("table") >= 1


@pytest.mark.parametrize("name", sorted(DOCUMENTS))
def test_each_example_document_has_code_and_its_images(name):
    """Guard: the parser finds each document's code blocks and plot images."""
    kinds = [kind for kind, _ in _segments(ROOT / name)]
    assert kinds.count("python") >= 1
    assert kinds.count("image") >= MIN_IMAGES.get(name, 0)


@pytest.mark.requires_graph
@pytest.mark.requires_ots
@pytest.mark.parametrize("name", sorted(DOCUMENTS))
def test_every_readme_block_runs_and_shows_its_output(name):
    """Run each document top to bottom; check each shown output and plot."""
    document = ROOT / name
    matplotlib.use("Agg")
    namespace: dict = {"__name__": "readme"}
    last_value: object = None
    block = 0
    checked = 0
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", FutureWarning)
        for kind, text in _segments(document):
            if kind == "python":
                block += 1
                last_value = _run(text, namespace, document)
                if isinstance(last_value, so.Plot):
                    last_value.plot()
            elif kind == "value":
                _assert_value_matches(text, last_value, block)
                checked += 1
            elif kind == "table":
                _assert_table_matches(text, last_value, block)
                checked += 1
            elif kind == "image" and not text.startswith("http"):
                assert (document.parent / text).is_file(), text
    assert checked >= MIN_SHOWN_OUTPUTS.get(name, 0)


@pytest.mark.requires_graph
@pytest.mark.parametrize("name", sorted(DOCUMENTS))
def test_readme_on_a_graph_only_install(graph_only_install, name):
    """Graph-only: the OTS blocks refuse, typed; every other block still matches."""
    from tenforty import BackendUnavailableError

    document = ROOT / name
    ots_blocks = DOCUMENTS[name]
    matplotlib.use("Agg")
    namespace: dict = {"__name__": "readme"}
    last_value: object = None
    block = 0
    refused: set[int] = set()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", FutureWarning)
        for kind, text in _segments(document):
            if kind == "python":
                block += 1
                try:
                    last_value = _run(text, namespace, document)
                except BackendUnavailableError:
                    refused.add(block)
                    continue
                if isinstance(last_value, so.Plot):
                    last_value.plot()
            elif block in refused:
                continue
            elif kind == "value":
                _assert_value_matches(text, last_value, block)
            elif kind == "table":
                _assert_table_matches(text, last_value, block)
    assert refused == ots_blocks, (
        f"update DOCUMENTS[{name!r}] to the blocks of {name} that need OTS"
    )
    assert block > len(ots_blocks)
