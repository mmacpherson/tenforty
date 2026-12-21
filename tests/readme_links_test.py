"""The README link reader agrees with CommonMark or refuses the input."""

import pytest

from tests.fixtures.readme_links import (
    REPOSITORY,
    UnsupportedMarkdownError,
    link_targets,
    repository_path,
)

FACTS = f"{REPOSITORY}docs/state-facts.md"


def test_reference_and_inline_links_resolve():
    """Full and collapsed-case references and inline links give their URLs."""
    markdown = (
        f"[Facts][facts], [again][FACTS] and [inline]({FACTS}).\n\n[facts]: {FACTS}\n"
    )
    assert link_targets(markdown) == ([FACTS, FACTS, FACTS], [])


def test_an_unused_definition_is_not_a_target():
    """A definition alone links nothing, so it cannot satisfy a guard."""
    assert link_targets(f"No link here.\n\n[facts]: {FACTS}\n") == ([], [])


def test_an_undefined_label_is_reported():
    """A label with no definition renders as text; it is reported."""
    assert link_targets("[Facts][facts]\n") == ([], ["facts"])


def test_a_duplicate_definition_is_refused():
    """CommonMark keeps the first definition; a broken first one must fail."""
    markdown = (
        "[facts][facts]\n\n"
        "[facts]: https://example.invalid/missing\n"
        f"[facts]: {FACTS}\n"
    )
    with pytest.raises(UnsupportedMarkdownError, match="defined twice"):
        link_targets(markdown)


def test_a_duplicate_differing_only_in_case_is_refused():
    """Labels match case-insensitively, so this is a duplicate too."""
    markdown = f"[x][facts]\n\n[Facts]: {FACTS}\n[facts]: {FACTS}\n"
    with pytest.raises(UnsupportedMarkdownError):
        link_targets(markdown)


def test_a_link_in_inline_code_is_not_a_link():
    """CommonMark renders a code span as code, not as a link."""
    markdown = f"`[facts][facts]` and ``[inline]({FACTS})``\n\n[facts]: {FACTS}\n"
    assert link_targets(markdown) == ([], [])


@pytest.mark.parametrize("fence", ["```", "~~~", "````", "~~~~"])
def test_a_link_in_a_fenced_block_is_not_a_link(fence):
    """Backtick and tilde fences, of any length, hold code."""
    markdown = (
        f"{fence}\n[facts][facts]\n[inline]({FACTS})\n{fence}\n\n[facts]: {FACTS}\n"
    )
    assert link_targets(markdown) == ([], [])


def test_a_tilde_fence_is_not_closed_by_backticks():
    """Only a fence of the same character closes a block."""
    markdown = f"~~~\n```\n[facts][facts]\n~~~\n\n[facts]: {FACTS}\n"
    assert link_targets(markdown) == ([], [])


def test_a_link_after_a_closed_fence_counts():
    """The reader resumes after a fence closes."""
    markdown = f"~~~\ncode\n~~~\n\n[facts][facts]\n\n[facts]: {FACTS}\n"
    assert link_targets(markdown) == ([FACTS], [])


def test_a_link_on_an_indented_code_line_is_refused():
    """An indented code block is not modeled, so a link there is refused."""
    with pytest.raises(UnsupportedMarkdownError, match="indented"):
        link_targets(f"Text.\n\n    [inline]({FACTS})\n")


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
