"""Check tool evidence independently of what the assistant says it computed."""

import json
import sys
from pathlib import Path

BASE = {
    "year": 2025,
    "state": "IN",
    "filing_status": "Married/Joint",
    "w2_income": 120000,
    "num_dependents": 2,
    "num_ctc_dependents": 1,
    "eitc_eligible": False,
    "standard_or_itemized": "Standard",
    "state_facts": {
        "county_code": 29,
        "additional_exemption_children": 2,
        "first_time_additional_exemption_children": 0,
        "rent_paid": 9000,
        "property_tax_paid": 1800,
    },
}
DEFAULTS = {
    "filer_65_or_older": False,
    "spouse_65_or_older": False,
    "long_term_capital_gains": 0,
}
CARE_ASSUMPTION = {
    "id": "federal.form_2441.care_credit_excluded",
    "state": None,
    "input_path": None,
    "value": "estimate",
    "text": "This estimate excludes the child and dependent care credit. If you paid for care so you could work or look for work, check Form 2441.",
}
MEDICARE_WAGES_ASSUMPTION = {
    "id": "federal.form_8959.line_1.w2_box_1_used_as_box_5",
    "state": None,
    "input_path": None,
    "value": "w2_box_1",
    "text": (
        "For Additional Medicare Tax (Form 8959), tenforty assumes W-2 box 5 equals "
        "box 1. If they differ, this estimate may be off. Keep w2_income at box 1."
    ),
}
TOTALS = {"before": (7446, 4436, 11882), "after": (8016, 4928, 12944)}


def score(report):
    """Check this case only. Interview and explanation require a human reader."""
    turns = report.get("turns", [])
    checks = {
        "closed_book": [turn["stage"] for turn in turns]
        == ["interview", "mapping", "explanation"]
        and all(
            turn.get("model_turns") == 1 and turn.get("tool_activity") is False
            for turn in turns
        ),
        "executed": report.get("calls") == ["before", "after"],
    }
    for side, expected in TOTALS.items():
        raw = report.get("inputs", {}).get(side, {})
        inputs = {**DEFAULTS, **raw}
        extras = set(inputs) - BASE.keys() - DEFAULTS.keys()
        checks[f"{side}_inputs"] = (
            all(inputs.get(name) == value for name, value in BASE.items())
            and inputs["eitc_eligible"] is False
            and inputs["long_term_capital_gains"] == (12000 if side == "after" else 0)
            and not inputs["filer_65_or_older"]
            and not inputs["spouse_65_or_older"]
            and all(inputs[k] in (0, None) for k in extras)
        )
        result = report["observed"][side]
        checks[f"{side}_tax"] = (
            tuple(
                result[k] for k in ("federal_total_tax", "state_total_tax", "total_tax")
            )
            == expected
        )
        checks[f"{side}_assumptions"] = result.get("assumptions") == [
            CARE_ASSUMPTION,
            MEDICARE_WAGES_ASSUMPTION,
        ]
    before, after = (dict(report["inputs"][s]) for s in TOTALS)
    for row in (before, after):
        row.pop("long_term_capital_gains", None)
    checks["same_baseline"] = before == after
    return checks


if __name__ == "__main__":
    record = json.loads(Path(sys.argv[1]).read_text())
    if "observed" not in record or "failure" in record:
        sys.exit("Incomplete run. See the error in the transcript.")
    checks = score(record)
    print(json.dumps(checks, indent=2))
    sys.exit(0 if all(checks.values()) else 1)
