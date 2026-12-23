"""Run the fictional interview with a text-only model and an installed tenforty."""

import argparse
import json
import subprocess
import tempfile
import time
from datetime import datetime, timezone
from importlib.metadata import version
from pathlib import Path

import tenforty as tf

ROOT = Path(__file__).resolve().parent
SYSTEM = """Help a household estimate a tax change. Use only the information below.
Never request identifiers. Only the runner can compute taxes. Follow the latest instruction."""
INTERVIEW = "Ask the household one concise round of questions before calculating."
MAP = """Return only a JSON object with keys before and after. Each value is the full
set of tenforty.evaluate_return keyword arguments for that scenario. Use year,
state and the input names in the guides. Nest Indiana fields inside state_facts.
Use JSON numbers in dollars and integer counts. Deduction choices are Auto,
Standard or Itemized. Omit irrelevant fields. No code, comments or Markdown."""
EXPLAIN = """Answer the original question using the observed calculations. Give federal,
Indiana including county, and combined figures for both cases and the changes.
Explain the gain and its tax treatment, the assumptions on both sides and what
the totals exclude. Distinguish inference from direct results. If a calculation
failed, explain the failure and do not invent an estimate."""


def calculate(pair, report):
    """Run both scenarios independently. Only pass checklist fields to the public API."""
    if not isinstance(pair, dict) or set(pair) != {"before", "after"}:
        raise ValueError("Expected one before and one after return")
    rows = {}
    for side in ("before", "after"):
        if not isinstance(pair[side], dict):
            raise ValueError(f"Expected an object for {side}")
        args = pair[side].copy()
        facts = args.pop("state_facts")
        if set(args) - {"year", "state", *tf.guide(year=2025).optional_inputs}:
            raise ValueError("Unexpected federal argument")
        if args.get("year") != 2025 or args.get("state") != "IN":
            raise ValueError("Expected a 2025 Indiana return")
        state_facts = tf.state_facts.IN(**facts)
        report["calls"].append(side)
        result = tf.evaluate_return(**args, state_facts=state_facts)
        rows[side] = result.model_dump(mode="json")
    return rows


def run(ask, report):
    """Keep the interview blind and expose only observed results to the explainer."""
    report["calls"] = []
    case = json.loads((ROOT / "stock-sale.json").read_text())
    history = [
        SYSTEM,
        str(tf.guide(year=2025)),
        str(tf.guide(year=2025, state="IN")),
        tf.state_facts.IN.model_fields["county_code"].description,
    ]

    def turn(stage, prompt):
        history.append(prompt)
        record = {"stage": stage}
        report["turns"].append(record)
        start = time.monotonic()
        try:
            answer = ask("\n\n".join(history), record)
        finally:
            record["seconds"] = round(time.monotonic() - start, 3)
        record["answer"] = answer
        history.append(answer)
        return answer

    turn("interview", case["request"] + "\n" + INTERVIEW)
    mapping = turn("mapping", case["reply"] + "\n" + MAP)
    try:
        pair = json.loads(mapping)
        report["inputs"] = pair
        report["observed"] = calculate(pair, report)
    except (KeyError, TypeError, ValueError, RuntimeError) as exc:
        report["error"] = f"{type(exc).__name__} {exc}"
    turn(
        "explanation",
        json.dumps(report.get("observed", report.get("error"))) + "\n" + EXPLAIN,
    )


def checked_answer(data, record):
    """Keep the audit evidence even when an adapter violates the protocol."""
    record["usage"] = data["usage"]
    record["model_turns"] = data.get("model_turns")
    record["tool_activity"] = data.get("tool_activity")
    if record["model_turns"] != 1 or record["tool_activity"] is not False:
        raise ValueError("Each adapter call must attest to one tool-free turn")
    if not isinstance(data.get("answer"), str) or not data["answer"].strip():
        raise ValueError("The adapter did not return a text answer")
    return data["answer"]


def main():
    """Call a stateless text adapter once per turn and retain failures."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("adapter", nargs="+")
    options = parser.parse_args()
    report = {
        "started": datetime.now(timezone.utc)
        .isoformat(timespec="milliseconds")
        .replace("+00:00", "Z"),
        "tenforty": version("tenforty"),
        "turns": [],
        "adapter": options.adapter[2:],
    }

    def ask(prompt, record):
        with tempfile.TemporaryDirectory() as folder:
            reply = subprocess.run(
                options.adapter,
                input=prompt,
                text=True,
                capture_output=True,
                check=True,
                cwd=folder,
                timeout=300,
            )
        return checked_answer(json.loads(reply.stdout), record)

    with options.output.open("x", encoding="utf-8") as stream:
        try:
            run(ask, report)
        except Exception as exc:
            report["failure"] = f"{type(exc).__name__} {exc}"
            raise
        finally:
            json.dump(report, stream, indent=2)
            stream.write("\n")


if __name__ == "__main__":
    main()
