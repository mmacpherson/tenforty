"""The README link reader sees exactly the links CommonMark renders."""

import pytest

from tests.fixtures.readme_links import REPOSITORY, link_targets, repository_path

FACTS = f"{REPOSITORY}docs/state-facts.md"
BROKEN = "https://example.invalid/missing"


def test_reference_and_inline_links_resolve():
    """Full, case-variant and inline links give their URLs."""
    markdown = (
        f"[Facts][facts], [again][FACTS] and [inline]({FACTS}).\n\n[facts]: {FACTS}\n"
    )
    assert link_targets(markdown) == ([FACTS, FACTS, FACTS], [])


def test_a_broken_first_duplicate_definition_wins():
    """CommonMark keeps the first definition, so the broken URL is the link."""
    markdown = f"[facts][facts]\n\n[facts]: {BROKEN}\n[facts]: {FACTS}\n"
    assert link_targets(markdown) == ([BROKEN], [])


def test_a_case_variant_duplicate_definition_does_not_override():
    """Labels match case-insensitively; the first definition still wins."""
    markdown = f"[x][facts]\n\n[Facts]: {BROKEN}\n[facts]: {FACTS}\n"
    assert link_targets(markdown) == ([BROKEN], [])


def test_a_link_in_inline_code_is_not_a_link():
    """A code span renders as code."""
    markdown = f"`[facts][facts]` and ``[inline]({FACTS})``\n\n[facts]: {FACTS}\n"
    assert link_targets(markdown) == ([], [])


@pytest.mark.parametrize("fence", ["```", "~~~", "````", "~~~~"])
def test_a_link_in_a_fenced_block_is_not_a_link(fence):
    """Backtick and tilde fences, of any length, hold code."""
    markdown = (
        f"{fence}\n[facts][facts]\n[inline]({FACTS})\n{fence}\n\n[facts]: {FACTS}\n"
    )
    assert link_targets(markdown) == ([], [])


def test_a_link_in_an_indented_code_block_is_not_a_link():
    """Four spaces after a blank line start a code block."""
    markdown = (
        f"Text.\n\n    [inline]({FACTS})\n    [facts][facts]\n\n[facts]: {FACTS}\n"
    )
    assert link_targets(markdown) == ([], [])


@pytest.mark.parametrize(
    "markdown",
    [
        "<!-- [State facts][state-facts] -->",
        "Text <!-- [State facts][state-facts] --> more.",
    ],
)
def test_a_link_in_an_html_comment_is_not_a_link(markdown):
    """Nothing inside an HTML comment renders."""
    assert link_targets(f"{markdown}\n\n[state-facts]: {FACTS}\n") == ([], [])


def test_an_escaped_opening_bracket_is_not_a_link():
    r"""``\[Facts](url)`` renders as text."""
    assert link_targets(f"\\[Facts]({FACTS})\n") == ([], [])


def test_a_missing_opening_bracket_is_not_a_link():
    """``Facts](url)`` renders as text."""
    assert link_targets(f"Facts]({FACTS})\n") == ([], [])


def test_an_unused_definition_is_not_a_target():
    """A definition alone links nothing, so it cannot satisfy a guard."""
    assert link_targets(f"No link here.\n\n[facts]: {FACTS}\n") == ([], [])


def test_an_undefined_label_is_reported():
    """An undefined reference renders as its literal text; it is reported."""
    assert link_targets("See [Facts][facts].\n") == ([], ["facts"])


def test_an_image_source_is_not_a_link_target():
    """A badge links to its href; its image source is not navigation."""
    markdown = f"[![badge](https://example.org/badge.svg)]({FACTS})\n"
    assert link_targets(markdown) == ([FACTS], [])


def test_link_syntax_in_image_alt_text_is_not_a_link():
    """Alt text renders as plain text: the image is not linked."""
    markdown = f"![[Facts]({FACTS})](https://example.org/badge.svg)\n"
    assert link_targets(markdown) == ([], [])


def test_a_badge_link_counts_once():
    """A link around an image is one ``<a>``, counted once."""
    markdown = f"[![badge](https://example.org/badge.svg)]({FACTS}) and more\n"
    assert link_targets(markdown) == ([FACTS], [])


def test_leftover_reference_text_in_code_is_not_undefined():
    """Literal ``[text][label]`` inside code is code, not a broken link."""
    markdown = "`[x][y]`\n\n```\n[a][b]\n```\n"
    assert link_targets(markdown) == ([], [])


@pytest.mark.parametrize(
    ("target", "path"),
    [
        (FACTS, "docs/state-facts.md"),
        (f"{REPOSITORY}docs/backends.md#states-before-2024", "docs/backends.md"),
        ("https://example.org/page#section", None),
        ("https://example.org/page", None),
        ("#local-heading", None),
    ],
)
def test_only_repository_urls_name_repository_paths(target, path):
    """An external URL with a fragment is not a repository path."""
    assert repository_path(target) == path
