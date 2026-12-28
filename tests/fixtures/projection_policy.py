"""Render the federal projection policy for review."""

from tenforty.federal.policy import DISCLOSURES
from tenforty.federal.policy import RULES as RULES
from tenforty.federal.policy import Estimate as Estimate

MARKER = "## Public argument rehearsal"


def render(signature):
    """Render the same rules used for admission, including scalar defaults."""
    rows = [
        MARKER,
        "",
        "Rule names identify admission and omission checks. Only applicable conventions and requested but undetermined fields produce records. The source column identifies the omitted-facts rows of the 26 December 2026 path-combination brief, supplemented by the scalar contract and dependent screen. Defaults follow each argument. Records describe estimate conventions and do not certify caller facts. Departure marks a difference from 2025. Decided marks the omission policies adopted on 2026-12-28.",
        "",
        "| Record or rule | Source and omitted arguments | Treatment | Decision |",
        "|---|---|---|---|",
    ]
    for key, rule in RULES.items():
        params = ", ".join(
            f"`{k}={signature.parameters[k].default!r}`"
            for k in rule.parameters.split()
        )
        flags = [
            label
            for label, active in (
                ("Decided 2026-12-28", rule.decided),
                ("Departure", rule.departure),
            )
            if active
        ]
        label = DISCLOSURES[key][0] if key in DISCLOSURES else key
        rows.append(
            f"| `{label}` | {rule.source}{(' ' + params) if params else ''} | {rule.treatment} | {', '.join(flags) or 'Convention'} |"
        )
    return "\n".join(rows) + "\n\n"


if __name__ == "__main__":
    from inspect import signature

    from scripts.generate_federal_preview import MARKER as manifest_marker
    from scripts.generate_federal_preview import PAGE
    from tenforty import evaluate_return

    text = PAGE.read_text(encoding="utf-8")
    start = text.split(manifest_marker)[0].split(MARKER)[0]
    PAGE.write_text(
        start
        + render(signature(evaluate_return))
        + text[text.index(manifest_marker) :],
        encoding="utf-8",
    )
