"""The link targets README.md uses, read by a CommonMark parser.

Links come from markdown-it-py's CommonMark parse: each ``link_open`` token's
href, with reference links already resolved by the parser (a duplicate
definition resolves to the first, as CommonMark specifies). Text the parser
does not make a link (code, HTML comments, escaped or unbalanced brackets) is
not a link here either. Image sources are not link targets.
"""

import re

from markdown_it import MarkdownIt

REPOSITORY = "https://github.com/mmacpherson/tenforty/blob/main/"

LEFTOVER_REFERENCE = re.compile(r"\[([^\]]+)\]\[([^\]]*)\]")


def _walk(tokens):
    for token in tokens:
        yield token
        if token.children:
            yield from _walk(token.children)


def _rendered_text(inline) -> str:
    parts = []
    for child in inline.children or ():
        if child.type == "text":
            parts.append(child.content)
        elif child.type in ("softbreak", "hardbreak"):
            parts.append(" ")
        else:
            parts.append("\0")
    return "".join(parts)


def link_targets(markdown: str) -> tuple[list[str], list[str]]:
    """Return every link target used, once per use, and undefined labels.

    An undefined reference link renders as its literal ``[text][label]``
    text; such leftovers are returned as undefined labels.
    """
    tokens = MarkdownIt("commonmark").parse(markdown, {})
    targets = [
        token.attrGet("href") for token in _walk(tokens) if token.type == "link_open"
    ]
    undefined = [
        label or text
        for token in tokens
        if token.type == "inline"
        for text, label in LEFTOVER_REFERENCE.findall(_rendered_text(token))
    ]
    return targets, undefined


def repository_path(target: str) -> str | None:
    """Return the repository file a link target names, or None for any other."""
    if not target.startswith(REPOSITORY):
        return None
    return target.removeprefix(REPOSITORY).split("#")[0]
