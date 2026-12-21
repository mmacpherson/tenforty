"""The link targets README.md uses, inline or by reference definition.

This is a small reader for the Markdown the README is written in, not a full
CommonMark parser. It reads inline links ``[text](url)`` and full or
collapsed reference links (``[text][label]``, ``[text][]``), and skips what
CommonMark renders as code: fenced blocks (backtick or tilde) and inline
code spans. What it cannot model it rejects rather than misreads: a label
defined twice (CommonMark keeps the first definition) and a link on a line
indented as a code block.
"""

import re

REPOSITORY = "https://github.com/mmacpherson/tenforty/blob/main/"

FENCE_OPEN = re.compile(r"^ {0,3}(`{3,}|~{3,})")
CODE_SPAN = re.compile(r"(?<!`)(`+)(?!`)(.+?)(?<!`)\1(?!`)", re.S)
DEFINITION = re.compile(r"^ {0,3}\[([^\]]+)\]:\s*(\S+)\s*$", re.M)
INLINE = re.compile(r"\]\(([^)\s]+)\)")
REFERENCE = re.compile(r"\[((?:[^\]\[]|\[[^\]]*\])+)\]\[([^\]]*)\]")
INDENTED_CODE = re.compile(r"^(?: {4}|\t)")


class UnsupportedMarkdownError(ValueError):
    """The document uses a construct this reader would misread."""


def _label(text: str) -> str:
    return " ".join(text.split()).casefold()


def _without_fences(markdown: str) -> str:
    kept = []
    fence: str | None = None
    for line in markdown.splitlines():
        opening = FENCE_OPEN.match(line)
        if fence is None:
            if opening:
                fence = opening.group(1)
                continue
            kept.append(line)
        elif (
            opening
            and opening.group(1)[0] == fence[0]
            and len(opening.group(1)) >= len(fence)
            and not line.strip().lstrip(fence[0])
        ):
            fence = None
    return "\n".join(kept)


def link_targets(markdown: str) -> tuple[list[str], list[str]]:
    """Return every link target used, once per use, and undefined labels.

    Inline links give their URL. A reference link gives its definition's
    URL. Definitions that no link uses are not targets. Raises
    ``UnsupportedMarkdownError`` for a duplicate definition or a link on a
    line indented as code.
    """
    prose = CODE_SPAN.sub(" ", _without_fences(markdown))
    definitions: dict[str, str] = {}
    for label, url in DEFINITION.findall(prose):
        key = _label(label)
        if key in definitions:
            raise UnsupportedMarkdownError(f"link label [{label}] is defined twice")
        definitions[key] = url
    uses = DEFINITION.sub("", prose)
    for line in uses.splitlines():
        if INDENTED_CODE.match(line) and (
            INLINE.search(line) or REFERENCE.search(line)
        ):
            raise UnsupportedMarkdownError(f"link on an indented line: {line!r}")
    targets = INLINE.findall(uses)
    undefined = []
    for text, label in REFERENCE.findall(uses):
        key = _label(label or text)
        if key in definitions:
            targets.append(definitions[key])
        else:
            undefined.append(label or text)
    return targets, undefined


def repository_path(target: str) -> str | None:
    """Return the repository file a link target names, or None for any other."""
    if not target.startswith(REPOSITORY):
        return None
    return target.removeprefix(REPOSITORY).split("#")[0]
