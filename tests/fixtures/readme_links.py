"""The link targets README.md uses, inline or by reference definition."""

import re

FENCE = re.compile(r"^```.*?^```", re.S | re.M)
DEFINITION = re.compile(r"^\[([^\]]+)\]:\s*(\S+)\s*$", re.M)
INLINE = re.compile(r"\]\(([^)\s]+)\)")
REFERENCE = re.compile(r"\[((?:[^\]\[]|\[[^\]]*\])+)\]\[([^\]]*)\]")


def _label(text: str) -> str:
    return " ".join(text.split()).casefold()


def link_targets(markdown: str) -> tuple[list[str], list[str]]:
    """Return every link target used, once per use, and undefined labels.

    Inline links give their URL. A reference link, full (``[text][label]``)
    or collapsed (``[text][]``), gives its definition's URL. Definitions
    that no link uses are not targets.
    """
    prose = FENCE.sub("", markdown)
    definitions = {_label(label): url for label, url in DEFINITION.findall(prose)}
    uses = DEFINITION.sub("", prose)
    targets = INLINE.findall(uses)
    undefined = []
    for text, label in REFERENCE.findall(uses):
        key = _label(label or text)
        if key in definitions:
            targets.append(definitions[key])
        else:
            undefined.append(label or text)
    return targets, undefined
