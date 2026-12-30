"""Compiler-generated public obligations for resolved tax graphs."""

from __future__ import annotations

import hashlib
import json
import math
from functools import cache
from pathlib import Path

from .form_declarations_generated import DECLARATIONS_BY_YEAR

FORMS_DIR = Path(__file__).with_name("forms")
MANIFEST_VERSION = 4
_MANIFEST_KEYS = frozenset(
    {
        "manifest_version",
        "schema_version",
        "graph_sha256",
        "year",
        "predicate_value_domain",
        "concepts",
        "derivations",
        "context_fields",
        "derived_fields",
        "federal",
        "forms",
        "inventory",
    }
)
GRAPH_SCHEMA_VERSION = 3
INTEGER_SAFE_BOUND = 2**53
_CONDITIONAL_FACT_CONCEPTS = {
    "state.age_65.subtractions": {"filer-age-65", "spouse-age-65"},
    "state.dependents.count": {"dependent-count"},
    "state.oh.rental_business_income": {"rental-income"},
    "state.itemized_deductions.federal_expenses": {
        "itemized-deductions",
        "federal-itemized",
        "state-and-local-taxes",
    },
    "ca.alternative_minimum_tax.incentive_stock_options": {
        "incentive-stock-option-gain",
    },
    "state.schedule_1_income.federal_amount": {"other-schedule-1-income"},
    "state.tax_exempt_interest.federal_amount": {"tax-exempt-interest"},
}
_LINE_CONDITIONAL_FACTS = frozenset(
    {
        "state.spouse_eligibility_income",
        "ia.senior",
        "ia.spouse_age",
        "ia.worksheet_column",
        "ia.spouse_income",
        "ia.spouse_taxable",
        "ia.treasury",
        "ia.municipal",
        "ia.retirement",
        "ga.low_children",
        "ga.low_limit",
        "ga.treasury",
        "ga.filer_age",
        "ga.spouse_age",
        "ga.filer_disability",
        "ga.spouse_disability",
        "ga.investment_owner",
        "ga.earned_owner",
        "ga.spouse_election",
        "ga.tax_breakdown",
        "nj.retirement_exclusion.filer_age_62",
        "nj.retirement_exclusion.spouse_age_62",
        "nj.retirement_exclusion.eligible_spouse_income",
    }
)


def _validate_line_conventions(form: dict) -> None:
    for convention in form.get("line_conventions", ()):
        if (
            set(convention)
            != {"id", "input", "node", "eitc_undetermined_only", "message"}
            or not all(
                isinstance(convention[key], str) and convention[key].strip()
                for key in ("id", "node", "message")
            )
            or not isinstance(convention["input"], str)
            or type(convention["eitc_undetermined_only"]) is not bool
        ):
            raise ValueError("invalid line-conditional assumption")


_REPORTED_WHEN_KEYS = frozenset({"id", "input", "value", "message", "when"})
_FEDERAL_KEYS = frozenset({"write", "facts", "reported_when", "invariants"})
# Concepts whose manifest normalization TaxReturnInput itself applies, so the
# validated input holds the value every graph reader sees.
_MODEL_NORMALIZED = frozenset({"ordinary-dividends"})


def _nonempty_text(value: object) -> bool:
    return isinstance(value, str) and bool(value.strip())


def _validate_report_condition(
    condition: object, request_concepts: dict[str, str], state_fields: dict[str, str]
) -> None:
    if not isinstance(condition, dict) or len(condition) != 1:
        raise ValueError("invalid reported_when condition")
    ((kind, operand),) = condition.items()
    if kind in ("always", "forced_itemized"):
        valid = operand is True
    elif kind in ("all", "any"):
        valid = isinstance(operand, list) and bool(operand)
        for item in operand if valid else ():
            _validate_report_condition(item, request_concepts, state_fields)
    elif kind == "not":
        _validate_report_condition(operand, request_concepts, state_fields)
        valid = True
    elif kind in ("nonzero", "positive"):
        valid = (
            isinstance(operand, dict)
            and set(operand) == {"concept"}
            and operand["concept"] in request_concepts
            and (kind == "nonzero" or request_concepts[operand["concept"]] != "Boolean")
        )
    elif kind == "present":
        valid = isinstance(operand, str) and operand in request_concepts
    elif kind == "state_true":
        valid = isinstance(operand, str) and state_fields.get(operand) == "Bool"
    elif kind == "state_present":
        valid = isinstance(operand, str) and operand in state_fields
    else:
        valid = False
    if not valid:
        raise ValueError("invalid reported_when condition")


_INVARIANT_KEYS = frozenset(
    {"id", "statuses", "when_present", "when_true", "predicates", "message"}
)
_STATUSES = frozenset(
    {"Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)"}
)


def _validate_entries(
    entries: object,
    request_concepts: dict[str, str],
    state_fields: dict[str, str],
    inputs: set[str],
) -> list[str]:
    """Check reported_when entries; ``inputs`` are the paths they may name."""
    if not isinstance(entries, list):
        raise ValueError("invalid reported_when section")
    for entry in entries:
        if not isinstance(entry, dict) or set(entry) != _REPORTED_WHEN_KEYS:
            raise ValueError("invalid reported_when entry")
        value = entry["value"]
        path = entry["input"]
        if not (
            _nonempty_text(entry["id"])
            and _nonempty_text(entry["message"])
            and (
                _nonempty_text(value)
                or (type(value) is int and abs(value) < INTEGER_SAFE_BOUND)
            )
            and isinstance(path, str)
            and (path == "" or path in inputs)
        ):
            raise ValueError("invalid reported_when entry")
        _validate_report_condition(entry["when"], request_concepts, state_fields)
    return [entry["id"] for entry in entries]


def _validate_federal_invariants(invariants: object, counts: frozenset[str]) -> None:
    if not isinstance(invariants, list):
        raise ValueError("invalid federal invariants")
    ids = []
    for invariant in invariants:
        if not isinstance(invariant, dict) or set(invariant) != _INVARIANT_KEYS:
            raise ValueError("invalid federal invariant")
        statuses = invariant["statuses"]
        predicates = invariant["predicates"]
        if not (
            _nonempty_text(invariant["id"])
            and _nonempty_text(invariant["message"])
            and isinstance(statuses, list)
            and statuses
            and len(statuses) == len(set(statuses))
            and set(statuses) <= _STATUSES
            and invariant["when_true"] == []
            and isinstance(invariant["when_present"], list)
            and set(invariant["when_present"]) <= counts
            and isinstance(predicates, list)
            and predicates
            and all(
                isinstance(p, dict)
                and set(p) == {"left", "op", "right"}
                and p["op"] == "le"
                and all(
                    isinstance(p[side], dict)
                    and set(p[side]) == {"concept"}
                    and p[side]["concept"] in counts
                    for side in ("left", "right")
                )
                for p in predicates
            )
        ):
            raise ValueError("invalid federal invariant")
        ids.append(invariant["id"])
    if len(ids) != len(set(ids)):
        raise ValueError("duplicate federal invariant")


def _validate_reported_when(manifest: dict) -> None:
    federal = manifest["federal"]
    if set(federal) != _FEDERAL_KEYS:
        raise ValueError("federal sections do not match this reader")
    normalized = {
        derivation["id"]
        for derivation in manifest["derivations"]
        if derivation["kind"] == "normalize"
    }
    request_concepts = {
        concept["id"]: concept["unit"]
        for concept in manifest["concepts"]
        if concept["meaning"] != "Derived"
        and (concept["id"] not in normalized or concept["id"] in _MODEL_NORMALIZED)
    }
    counts = frozenset(
        concept["id"]
        for concept in manifest["concepts"]
        if concept["meaning"] != "Derived" and concept["unit"] == "NumberOfPeople"
    )
    fields = {concept["field"] for concept in manifest["concepts"]}
    federal_ids = _validate_entries(
        federal["reported_when"], request_concepts, {}, fields
    )
    if len(federal_ids) != len(set(federal_ids)):
        raise ValueError("duplicate reported assumption id")
    _validate_federal_invariants(federal["invariants"], counts)
    for form in manifest["forms"]:
        state_fields = {
            fact["field"]: fact["unit"]
            for fact in form["facts"]
            if fact["kind"] == "state"
        }
        prefix = f"state_facts.{form['jurisdiction']}."
        ids = [entry["id"] for entry in form["conventions"]]
        ids += [entry["id"] for entry in form.get("line_conventions", ())]
        ids += _validate_entries(
            form["reported_when"],
            request_concepts,
            state_fields,
            {prefix + field for field in state_fields},
        )
        if len(ids) != len(set(ids)):
            raise ValueError("duplicate reported assumption id")


def _validate_conditional_facts(manifest: dict) -> None:
    concepts = {concept["id"] for concept in manifest["concepts"]}
    _validate_reported_when(manifest)
    for form in manifest["forms"]:
        _validate_line_conventions(form)
        for fact in form["facts"]:
            if "nonnegative_public_amount" in fact and (
                type(fact["nonnegative_public_amount"]) is not bool
                or fact["kind"] != "state"
                or fact["unit"] != "Dollars"
            ):
                raise ValueError("invalid public nonnegative amount")
            if "required_when" not in fact:
                continue
            conditions = fact["required_when"]
            if (
                fact["kind"] != "state"
                or not isinstance(conditions, list)
                or not conditions
            ):
                raise ValueError("conditional requirements must belong to a state fact")
            for condition in conditions:
                if "line" in condition:
                    if (
                        condition["id"] not in _LINE_CONDITIONAL_FACTS
                        or condition["concepts"] != []
                        or condition["unless_standard"] is not False
                        or not isinstance(condition["line"], str)
                        or not condition["statuses"]
                        or not isinstance(condition["description"], str)
                        or not condition["description"].strip()
                    ):
                        raise ValueError("invalid line-conditional fact requirement")
                    continue
                if (
                    condition["id"] not in _CONDITIONAL_FACT_CONCEPTS
                    or not isinstance(condition["description"], str)
                    or not condition["description"].strip()
                    or type(condition["unless_standard"]) is not bool
                    or not isinstance(condition["concepts"], list)
                    or len(condition["concepts"]) != len(set(condition["concepts"]))
                    or not set(condition["concepts"]) <= concepts
                    or set(condition["concepts"])
                    != _CONDITIONAL_FACT_CONCEPTS[condition["id"]]
                ):
                    raise ValueError("invalid conditional fact requirement")


@cache
def verify_graph_artifact(directory: Path, year: int) -> tuple[str, dict]:
    """Read exactly the graph bytes identified by the matching manifest."""
    graph_path = directory / f"us_tax_graph_{year}.json"
    try:
        graph = graph_path.read_bytes()
        manifest_bytes = graph_path.with_suffix(".manifest.json").read_bytes()
        if (
            hashlib.sha256(manifest_bytes).hexdigest()
            != DECLARATIONS_BY_YEAR[year]["manifest_sha256"]
        ):
            raise ValueError("manifest bytes do not match generated declarations")
        manifest = json.loads(manifest_bytes)
        if set(manifest) != _MANIFEST_KEYS:
            raise ValueError("manifest sections do not match this reader")
        identity = (
            manifest["manifest_version"],
            manifest["schema_version"],
            manifest["year"],
            manifest["graph_sha256"],
        )
        expected = (
            MANIFEST_VERSION,
            GRAPH_SCHEMA_VERSION,
            year,
            hashlib.sha256(graph).hexdigest(),
        )
        _validate_conditional_facts(manifest)
        graph_meta = json.loads(graph)["meta"]
        if identity != expected or (
            graph_meta["schema_version"],
            graph_meta["year"],
        ) != (GRAPH_SCHEMA_VERSION, year):
            raise ValueError("manifest metadata does not match graph bytes")
    except (OSError, KeyError, TypeError, ValueError) as error:
        raise ValueError(f"{year} graph/manifest identity check failed") from error
    return graph.decode("utf-8"), manifest


@cache
def manifest_for(year: int) -> dict | None:
    """Return generated manifest data for shipped graph years."""
    if year not in DECLARATIONS_BY_YEAR:
        return None
    return verify_graph_artifact(FORMS_DIR, year)[1]


@cache
def by_jurisdiction(year: int) -> dict[str, dict]:
    """Look up each migrated form by its public jurisdiction."""
    manifest = manifest_for(year)
    return (
        {form["jurisdiction"]: form for form in manifest["forms"]} if manifest else {}
    )


def manifest_years() -> tuple[int, ...]:
    """List the graph years in the generated package declarations."""
    return tuple(sorted(DECLARATIONS_BY_YEAR))


@cache
def concept_fields(year: int) -> dict[str, tuple[str, ...]]:
    """Map a semantic concept ID to the name and aliases used for lowering."""
    manifest = manifest_for(year)
    if manifest is None:
        return {}
    return {
        concept["id"]: (concept["field"], *concept["aliases"])
        for concept in manifest["concepts"]
    }


def jurisdiction_form(year: int, state: str | None) -> dict | None:
    """Return declarations for a jurisdiction that has migrated."""
    return by_jurisdiction(year).get(state)


def limitation_reasons(
    year: int, state: str, status: str, surface: str, output: str
) -> tuple[str, ...]:
    """Potential limits on a public output imposed by compiler declarations."""
    form = jurisdiction_form(year, state)
    if form is None:
        return ()
    if output not in {entry["field"] for entry in form["outputs"]}:
        return ()
    stubs = [stub["bead"] for stub in form["stubs"] if output in stub["outputs"]]
    unavailable = [
        f"state_facts.{state}.{fact['field']}"
        if fact["kind"] == "state"
        else fact["node"]
        for fact in form["facts"]
        if surface not in fact["surfaces"]
        and any(
            policy["status"] == status and policy["absence"] == "required"
            for policy in fact["policies"]
        )
    ]
    return tuple(stubs + unavailable)


def _fact_value_details(value: object, unit: str) -> dict:
    details = {"unit": unit}
    if isinstance(value, (int, bool)) or (
        isinstance(value, float) and math.isfinite(value)
    ):
        details["value"] = value
    return details


def require_writable_node(
    declarations: dict, node: str, value: object, *, validate_discrete: bool = False
) -> None:
    """Refuse stub writes in Python and enforce applicable typed setter policies."""
    from .models import UnsupportedInputError

    for stub in declarations["stubs"]:
        if node == stub["node"]:
            raise UnsupportedInputError(
                f"{node} is an unimplemented computation ({stub['bead']})",
                code="stub_write",
                identifier=node,
                details={"bead": stub["bead"]},
            )
    if not validate_discrete:
        return
    fact = next((fact for fact in declarations["facts"] if fact["node"] == node), None)
    if fact is None:
        return
    unit = fact["unit"]
    if unit == "Count" and (
        isinstance(value, bool)
        or not isinstance(value, (int, float))
        or not 0 <= value < INTEGER_SAFE_BOUND
        or int(value) != value
    ):
        raise UnsupportedInputError(
            f"{node} must be a nonnegative integer below 2^53",
            code="fact_value_domain",
            identifier=node,
            details=_fact_value_details(value, "Count"),
        )
    if unit == "Bool" and value not in (0, 1):
        raise UnsupportedInputError(
            f"{node} must be Boolean (0 or 1)",
            code="fact_value_domain",
            identifier=node,
            details=_fact_value_details(value, "Bool"),
        )

    if (
        fact is not None
        and fact["whole_dollars"]
        and (
            isinstance(value, bool)
            or not isinstance(value, (int, float))
            or not -INTEGER_SAFE_BOUND < value < INTEGER_SAFE_BOUND
            or int(value) != value
        )
    ):
        raise UnsupportedInputError(
            f"{node} must be a whole-dollar amount in the exact integer range",
            code="fact_value_domain",
            identifier=node,
            details=_fact_value_details(value, "Dollars"),
        )
