"""The link targets README.md uses, as rendered by a CommonMark parser.

The document is rendered to HTML with markdown-it-py in CommonMark mode, and
the targets are the ``href`` of every ``<a>`` element in that HTML, so what
this reports is exactly what renders. The parser resolves reference links
(a duplicate definition resolves to the first, as CommonMark specifies), and
text it does not make a link (code, HTML comments, escaped or unbalanced
brackets, link syntax inside image alt text) yields no ``<a>``. Image sources
are not link targets; a badge link around an image counts once, by its
``<a>``.
"""

import re
from html.parser import HTMLParser

from markdown_it import MarkdownIt

REPOSITORY = "https://github.com/mmacpherson/tenforty/blob/main/"

LEFTOVER_REFERENCE = re.compile(r"\[([^\]]+)\]\[([^\]]*)\]")
CODE_ELEMENTS = frozenset({"code", "pre"})


class _Links(HTMLParser):
    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.targets: list[str] = []
        self.text: list[str] = []
        self._code_depth = 0

    def handle_starttag(self, tag, attrs):
        if tag == "a":
            href = dict(attrs).get("href")
            if href is not None:
                self.targets.append(href)
        if tag in CODE_ELEMENTS:
            self._code_depth += 1
        self.text.append("\0")

    def handle_endtag(self, tag):
        if tag in CODE_ELEMENTS:
            self._code_depth -= 1
        self.text.append("\0")

    def handle_data(self, data):
        self.text.append("\0" if self._code_depth else data)


def link_targets(markdown: str) -> tuple[list[str], list[str]]:
    """Return every rendered link target, once per ``<a>``, and undefined labels.

    An undefined reference link renders as its literal ``[text][label]``
    text; such leftovers outside code are returned as undefined labels.
    """
    links = _Links()
    links.feed(MarkdownIt("commonmark").render(markdown))
    links.close()
    text = "".join(links.text)
    undefined = [label or name for name, label in LEFTOVER_REFERENCE.findall(text)]
    return links.targets, undefined


def repository_path(target: str) -> str | None:
    """Return the repository file a link target names, or None for any other."""
    if not target.startswith(REPOSITORY):
        return None
    return target.removeprefix(REPOSITORY).split("#")[0]
