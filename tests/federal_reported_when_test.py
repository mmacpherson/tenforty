"""Federal assumptions and bounds the manifest declares (manifest v4 federal section)."""

import hashlib
from copy import deepcopy

import pytest
from pydantic import ValidationError

from tenforty import evaluate_return, evaluate_returns, state_facts
from tenforty.form_manifest import _validate_conditional_facts, manifest_for

F8959 = "federal.form_8959.line_1.w2_box_1_used_as_box_5"
CTC_ALL = "federal.schedule_8812.line_4.all_dependents_qualifying_children"
FEDERAL = {F8959, CTC_ALL}
RETIREMENT = "federal.retirement_distributions.no_additional_tax"
SPECIAL_GAINS = "federal.schedule_d.lines_18_19.final_amounts_as_supplied"

# SHA-256 of each record's canonical JSON as the hand-written graph code wrote
# it before the declarations moved to the manifest (main at 36b387a0).
RECORD_SHA256 = {
    F8959: "5a6d6148a8856d85e30e0f72f89905849dc58ed9135b761c214836692e747857",
    CTC_ALL: "e18d0f18b448c51e102c5b40340e92a66d44efec1ce0612b1855a3174e96c615",
}
RECORD_FIELDS = {
    F8959: (None, None, "w2_box_1"),
    CTC_ALL: (None, "num_ctc_dependents", "all_dependents"),
}


def _federal(year: int, state: str | None = None, **inputs) -> set[str]:
    result = evaluate_return(year=year, state=state, backend="graph", **inputs)
    return {record.id for record in result.assumptions} & FEDERAL


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", [None, "NY", "WA"])
def test_federal_records_keep_every_serialized_byte(year, state):
    """Each record serializes exactly as before, on federal-only and state returns."""
    result = evaluate_return(
        year=year, state=state, backend="graph", w2_income=50_000, num_dependents=2
    )
    records = {r.id: r for r in result.assumptions if r.id in FEDERAL}
    assert set(records) == FEDERAL
    for record_id, record in records.items():
        assert (record.state, record.input_path, record.value) == RECORD_FIELDS[
            record_id
        ]
        digest = hashlib.sha256(record.to_json().encode()).hexdigest()
        assert digest == RECORD_SHA256[record_id]


@pytest.mark.parametrize("year", [2024, 2025])
def test_medicare_wages_record_needs_positive_wages(year):
    """Negative and zero wages report nothing; any positive amount reports.

    A negative wage is refused before any record; the predicate's own reading
    of a negative amount is tested below.
    """
    with pytest.raises(ValidationError) as refused:
        _federal(year, w2_income=-5_000)
    assert refused.value.errors()[0]["loc"] == ("w2_income",)
    assert _federal(year, w2_income=0) == set()
    assert _federal(year, w2_income=0.01) == {F8959}
    assert _federal(year, w2_income=40_000) == {F8959}


@pytest.mark.parametrize("year", [2024, 2025])
def test_child_record_needs_positive_dependents_and_an_omitted_ctc_count(year):
    """An explicit CTC count, 0 included, settles it; null is omission.

    A negative count reports nothing because it is refused before any record.
    """
    with pytest.raises(ValidationError) as refused:
        _federal(year, num_dependents=-1)
    assert refused.value.errors()[0]["loc"] == ("num_dependents",)
    assert _federal(year, num_dependents=0) == set()
    assert _federal(year, num_dependents=2) == {CTC_ALL}
    assert _federal(year, num_dependents=2, num_ctc_dependents=None) == {CTC_ALL}
    assert _federal(year, num_dependents=2, num_ctc_dependents=0) == set()
    assert _federal(year, num_dependents=2, num_ctc_dependents=1) == set()


def test_batch_rows_report_the_federal_records():
    """evaluate_returns writes the scalar records on every row.

    A batch with a negative wage row is refused whole.
    """
    with pytest.raises(ValidationError):
        evaluate_returns(year=2025, w2_income=[-100, 0, 90_000], backend="graph")
    frame = evaluate_returns(
        year=2025,
        w2_income=[0, 0.01, 90_000],
        num_dependents=[0, 2],
        num_ctc_dependents=[None, 0],
        backend="graph",
    )
    for row in frame.to_dicts():
        scalar = evaluate_return(
            year=2025,
            w2_income=row["w2_income"],
            num_dependents=row["num_dependents"],
            num_ctc_dependents=row["num_ctc_dependents"],
            backend="graph",
        )
        assert row["assumptions"] == [r.to_json() for r in scalar.assumptions]


@pytest.mark.parametrize(
    ("num_dependents", "num_ctc_dependents"), [(1, 2), (None, 1), (0, 1)]
)
def test_ctc_count_bound_keeps_the_public_refusal(num_dependents, num_ctc_dependents):
    """Python's own model refusal is unchanged; the manifest bound is Rust's copy."""
    inputs = {"num_ctc_dependents": num_ctc_dependents}
    if num_dependents is not None:
        inputs["num_dependents"] = num_dependents
    with pytest.raises(ValidationError) as caught:
        evaluate_return(year=2025, backend="graph", **inputs)
    (error,) = caught.value.errors()
    assert error["type"] == "value_error"
    assert error["msg"] == (
        f"Value error, num_ctc_dependents={num_ctc_dependents} exceeds "
        f"num_dependents={num_dependents or 0}: num_dependents is the total "
        "number of dependents, and the child tax credit children are among them."
    )


def test_equal_counts_are_accepted():
    """The bound is inclusive."""
    result = evaluate_return(
        year=2025, backend="graph", num_dependents=2, num_ctc_dependents=2
    )
    assert CTC_ALL not in {r.id for r in result.assumptions}


def test_federal_records_are_independent_of_state_facts():
    """A state return with state facts reports the same federal records."""
    facts = state_facts.NY(public_employee_414h_contributions=0)
    result = evaluate_return(
        year=2025, state="NY", backend="graph", w2_income=1, state_facts=facts
    )
    assert {r.id for r in result.assumptions} & FEDERAL == {F8959}


def _federal_entry(manifest: dict, index: int) -> dict:
    return manifest["federal"]["reported_when"][index]


def _invariant(manifest: dict) -> dict:
    return manifest["federal"]["invariants"][0]


def _predicate(manifest: dict) -> dict:
    return _invariant(manifest)["predicates"][0]


REFUSED = {
    "federal_state_present": lambda m: _federal_entry(m, 0).update(
        when={"not": {"state_present": "state_wages"}}
    ),
    "federal_input_not_a_field": lambda m: _federal_entry(m, 1).update(
        input="state_facts.NY.num_ctc_dependents"
    ),
    "federal_duplicate_id": lambda m: _federal_entry(m, 1).update(
        id=_federal_entry(m, 0)["id"]
    ),
    "federal_unknown_key": lambda m: _federal_entry(m, 0).update(state=None),
    "positive_extra_key": lambda m: _federal_entry(m, 0).update(
        when={"positive": {"concept": "wages", "strict": True}}
    ),
    "positive_derived": lambda m: _federal_entry(m, 0).update(
        when={"positive": {"concept": "ctc-qualifying-children"}}
    ),
    "positive_boolean": lambda m: _federal_entry(m, 0).update(
        when={"positive": {"concept": "filer-blind"}}
    ),
    "nested_positive_boolean": lambda m: _federal_entry(m, 1).update(
        when={
            "all": [
                {"positive": {"concept": "dependent-count"}},
                {"not": {"positive": {"concept": "spouse-blind"}}},
            ]
        }
    ),
    "state_positive_boolean": lambda m: next(
        f for f in m["forms"] if f["jurisdiction"] == "NY"
    )["reported_when"][0].update(
        when={"any": [{"positive": {"concept": "filer-blind"}}]}
    ),
    "federal_section_missing": lambda m: m["federal"].pop("invariants"),
    "invariant_unknown_operator": lambda m: _predicate(m).update(op="lt"),
    "invariant_node_operand": lambda m: _predicate(m).update(
        left={"node": "us_form_8812_L1_num_qualifying_children"}
    ),
    "invariant_money_operand": lambda m: _predicate(m).update(
        right={"concept": "wages"}
    ),
    "invariant_derived_operand": lambda m: _predicate(m).update(
        right={"concept": "ctc-other-dependents"}
    ),
    "invariant_when_present_not_a_count": lambda m: _invariant(m).update(
        when_present=["wages"]
    ),
    "invariant_when_true": lambda m: _invariant(m).update(
        when_true=["eitc-eligibility"]
    ),
    "invariant_unknown_key": lambda m: _invariant(m).update(field="x"),
    "invariant_no_predicates": lambda m: _invariant(m).update(predicates=[]),
    "invariant_no_statuses": lambda m: _invariant(m).update(statuses=[]),
    "invariant_unknown_status": lambda m: _invariant(m).update(statuses=["Joint"]),
    "invariant_duplicate_id": lambda m: m["federal"]["invariants"].append(
        deepcopy(_invariant(m))
    ),
}


def test_shipped_federal_sections_pass_the_reader():
    """The unmodified manifest is accepted, so each refusal below is the mutation's."""
    manifest = deepcopy(manifest_for(2025))
    assert [e["id"] for e in manifest["federal"]["reported_when"]] == sorted(
        FEDERAL | {RETIREMENT, SPECIAL_GAINS}
    )
    assert manifest["federal"]["invariants"] == [
        {
            "id": "ctc-dependent-count-bound",
            "statuses": [
                "Single",
                "Married/Joint",
                "Married/Sep",
                "Head_of_House",
                "Widow(er)",
            ],
            "when_present": ["ctc-dependent-count"],
            "when_true": [],
            "predicates": [
                {
                    "left": {"concept": "ctc-dependent-count"},
                    "op": "le",
                    "right": {"concept": "dependent-count"},
                }
            ],
            "message": "num_ctc_dependents cannot exceed num_dependents.",
        }
    ]
    _validate_conditional_facts(manifest)


def test_positive_is_refused_only_on_booleans():
    """A Boolean is never positive or not; nonzero over one stays allowed."""
    manifest = deepcopy(manifest_for(2025))
    _federal_entry(manifest, 0).update(when={"nonzero": {"concept": "filer-blind"}})
    _validate_conditional_facts(manifest)
    _federal_entry(manifest, 0).update(when={"positive": {"concept": "filer-blind"}})
    with pytest.raises(ValueError, match="invalid reported_when condition"):
        _validate_conditional_facts(manifest)


@pytest.mark.parametrize("mutation", sorted(REFUSED))
def test_reader_refuses_malformed_federal_sections(mutation):
    """Every federal declaration outside the closed schema is refused at load."""
    manifest = deepcopy(manifest_for(2025))
    REFUSED[mutation](manifest)
    with pytest.raises((ValueError, KeyError)):
        _validate_conditional_facts(manifest)


@pytest.mark.parametrize(
    ("value", "holds"),
    [(-5_000, False), (-0.01, False), (0, False), (-0.0, False), (0.01, True)],
)
def test_positive_predicate_is_strictly_positive_on_a_signed_amount(value, holds):
    """The positive condition is false for a negative amount, not only for 0.

    Public wages can no longer be negative, so the predicate is read here
    directly, on a signed amount.
    """
    from tenforty.state_facts import _report_condition_holds

    condition = {"positive": {"concept": "business-income"}}
    fields = {"business-income": ("self_employment_income",)}
    inputs = {"self_employment_income": value}
    assert (
        _report_condition_holds(condition, fields, inputs, frozenset(inputs), {})
        is holds
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_retirement_record_matches_the_ots_record_and_needs_a_taxable_amount(year):
    """The declared record is the OTS route's, reported only for a positive taxable amount."""

    def records(**inputs):
        result = evaluate_return(year=year, backend="graph", **inputs)
        return [r for r in result.assumptions if r.id == RETIREMENT]

    assert records(ira_distributions=5_000, taxable_ira_distributions=0) == []
    assert records(pensions=5_000, taxable_pensions=0) == []
    (graph_record,) = records(pensions=5_000, taxable_pensions=1)
    (ira_record,) = records(ira_distributions=5_000, taxable_ira_distributions=5_000)
    assert graph_record == ira_record == state_facts.RETIREMENT_DISTRIBUTIONS_ASSUMPTION
