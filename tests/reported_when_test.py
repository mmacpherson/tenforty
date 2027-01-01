"""State assumptions a graph form declares in ``reported_when`` (manifest v4)."""

import hashlib
from copy import deepcopy

import pytest

from tenforty import evaluate_return, evaluate_returns, state_facts
from tenforty.form_manifest import _validate_conditional_facts, manifest_for
from tenforty.state_facts import FactRow, recorded_assumptions

NY_CITY = "ny.it201.city_resident_tax_not_included"
NY_414H = "ny.it201.line_21.no_414h_contributions"
MI_CITY = "mi.city_income_tax_not_included"
MI_US_INTEREST = "mi.schedule_1.line_10.us_obligation_interest_taxed"
PA_WAGES = "pa.pa_40.line_1a.federal_wages"
DECLARED = {NY_CITY, NY_414H, MI_CITY, MI_US_INTEREST, PA_WAGES}

# SHA-256 of each record's canonical JSON as the hand-written graph code wrote
# it before the declarations moved to the manifest (main at e8190958): the
# Michigan's interest notice now omits the internal issue reference.
RECORD_SHA256 = {
    MI_CITY: "99883c38c228583adc1a21cbf10a4caace47760f98c330593f49da7ba9e17458",
    MI_US_INTEREST: "7754877a2fa16f2b23cc06cd23cbb55d8f8381258fdaf62b086e7d15ce8c4bde",
    NY_CITY: "aa1117031ad7115d7eb961e55328f0603d5bea12b571b2efe0d038758ecaeb3f",
    NY_414H: "5967dbcf1c5bba8619754f1787f48e720962847d34ffa332283c315192601850",
    PA_WAGES: "cddfda3f996bbd8c323faf6e6ea190548b7c0bf191b95cc7a789762ead9cbef5",
}
RECORD_FIELDS = {
    MI_CITY: ("MI", None, "not_included"),
    MI_US_INTEREST: ("MI", "state_facts.MI.subtractions", "taxed"),
    NY_CITY: ("NY", None, "not_included"),
    NY_414H: ("NY", "state_facts.NY.public_employee_414h_contributions", 0),
    PA_WAGES: ("PA", "state_facts.PA.state_wages", "w2_box_1"),
}


def _declared(result) -> dict[str, object]:
    return {record.id: record for record in result.assumptions if record.id in DECLARED}


def _graph(state: str, year: int = 2025, facts=None, **inputs) -> set[str]:
    result = evaluate_return(
        year=year, state=state, backend="graph", state_facts=facts, **inputs
    )
    return set(_declared(result))


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("state", "inputs"),
    [
        ("NY", {"w2_income": 90_000}),
        ("MI", {"w2_income": 90_000, "taxable_interest": 100}),
        ("PA", {"w2_income": 75_000}),
    ],
)
def test_declared_records_keep_every_serialized_byte(year, state, inputs):
    """Each record serializes exactly as before, with its typed value."""
    records = _declared(
        evaluate_return(year=year, state=state, backend="graph", **inputs)
    )
    assert records
    for record_id, record in records.items():
        assert (record.state, record.input_path, record.value) == RECORD_FIELDS[
            record_id
        ]
        assert type(record.value) is type(RECORD_FIELDS[record_id][2])
        encoded = record.to_json()
        assert hashlib.sha256(encoded.encode()).hexdigest() == RECORD_SHA256[record_id]


@pytest.mark.parametrize("year", [2024, 2025])
def test_city_notices_apply_to_every_return(year):
    """The city notices are unconditional, even with no income."""
    assert _graph("NY", year) == {NY_CITY}
    assert _graph("MI", year) == {MI_CITY}


@pytest.mark.parametrize("year", [2024, 2025])
def test_ny_414h_needs_wages_and_no_supplied_amount(year):
    """Wages without the fact report it; the fact, 0 included, settles it."""
    assert NY_414H in _graph("NY", year, w2_income=90_000)
    assert NY_414H not in _graph("NY", year, taxable_interest=5_000)
    for amount in (0, 1_500):
        facts = state_facts.NY(public_employee_414h_contributions=amount)
        assert NY_414H not in _graph("NY", year, facts, w2_income=90_000)


@pytest.mark.parametrize("year", [2024, 2025])
def test_mi_us_interest_reads_normalized_dividends_and_supplied_subtractions(year):
    """Qualified dividends alone count; an explicit 0 subtraction settles it."""
    assert MI_US_INTEREST not in _graph("MI", year, w2_income=90_000)
    assert MI_US_INTEREST in _graph("MI", year, taxable_interest=100)
    assert MI_US_INTEREST in _graph("MI", year, ordinary_dividends=100)
    assert MI_US_INTEREST in _graph(
        "MI", year, w2_income=90_000, qualified_dividends=500
    )
    zero = state_facts.MI(subtractions=0)
    assert MI_US_INTEREST not in _graph("MI", year, zero, taxable_interest=100)
    omitted = state_facts.MI(subtractions=None)
    assert MI_US_INTEREST in _graph("MI", year, omitted, taxable_interest=100)


@pytest.mark.parametrize("year", [2024, 2025])
def test_pa_wages_need_w2_wages_and_no_state_wages(year):
    """Federal W-2 wages without box 16 report it; state_wages, 0 included, settles it."""
    assert _graph("PA", year, w2_income=75_000) == {PA_WAGES}
    assert _graph("PA", year, taxable_interest=5_000) == set()
    for amount in (0, 70_000):
        facts = state_facts.PA(state_wages=amount)
        assert _graph("PA", year, facts, w2_income=75_000) == set()


def test_batch_rows_report_the_same_records():
    """evaluate_returns writes the scalar records on every row."""
    frame = evaluate_returns(
        year=2025,
        state="MI",
        filing_status=["Single", "Married/Joint"],
        w2_income=[0, 90_000],
        qualified_dividends=[0, 500],
        backend="graph",
    )
    for row in frame.to_dicts():
        scalar = evaluate_return(
            year=2025,
            state="MI",
            filing_status=row["filing_status"],
            w2_income=row["w2_income"],
            qualified_dividends=row["qualified_dividends"],
            backend="graph",
        )
        assert row["assumptions"] == [record.to_json() for record in scalar.assumptions]


def _form(manifest: dict, jurisdiction: str) -> dict:
    return next(f for f in manifest["forms"] if f["jurisdiction"] == jurisdiction)


def _entry(manifest: dict, jurisdiction: str, index: int) -> dict:
    return _form(manifest, jurisdiction)["reported_when"][index]


REFUSED = {
    "unsafe_integer_value": lambda m: _entry(m, "NY", 1).update(value=2**53),
    "federal_section_missing": lambda m: m["federal"].pop("reported_when"),
    "form_section_missing": lambda m: _form(m, "NY").pop("reported_when"),
    "unknown_key": lambda m: _entry(m, "NY", 0).update(scope="NY"),
    "bool_value": lambda m: _entry(m, "NY", 1).update(value=False),
    "float_value": lambda m: _entry(m, "NY", 1).update(value=0.0),
    "empty_value": lambda m: _entry(m, "NY", 0).update(value=" "),
    "empty_message": lambda m: _entry(m, "NY", 0).update(message=""),
    "amount_as_boolean": lambda m: _entry(m, "NY", 0).update(
        when={"state_true": "itemized_deductions"}
    ),
    "always_false": lambda m: _entry(m, "NY", 0).update(when={"always": False}),
    "forced_itemized_false": lambda m: _entry(m, "VA", 0).update(
        when={"forced_itemized": False}
    ),
    "empty_all": lambda m: _entry(m, "NY", 1).update(when={"all": []}),
    "empty_any": lambda m: _entry(m, "MI", 1)["when"]["all"].__setitem__(
        0, {"any": []}
    ),
    "two_keys": lambda m: _entry(m, "NY", 0).update(
        when={"always": True, "present": "wages"}
    ),
    "unknown_condition": lambda m: _entry(m, "NY", 0).update(
        when={"status_in": ["Single"]}
    ),
    "nonzero_extra_key": lambda m: _entry(m, "NY", 1)["when"]["all"].__setitem__(
        0, {"nonzero": {"concept": "wages", "scale": 2}}
    ),
    "unknown_concept": lambda m: _entry(m, "NY", 1)["when"]["all"].__setitem__(
        0, {"nonzero": {"concept": "salary"}}
    ),
    "derived_concept": lambda m: _entry(m, "NY", 1)["when"]["all"].__setitem__(
        0, {"present": "ctc-qualifying-children"}
    ),
    "normalization_python_does_not_apply": lambda m: _entry(m, "NY", 1)["when"][
        "all"
    ].__setitem__(0, {"nonzero": {"concept": "itemized-deductions"}}),
    "foreign_state_fact": lambda m: _entry(m, "NY", 1)["when"]["all"].__setitem__(
        1, {"not": {"state_present": "state_wages"}}
    ),
    "input_foreign_jurisdiction": lambda m: _entry(m, "NY", 1).update(
        input="state_facts.PA.public_employee_414h_contributions"
    ),
    "input_unknown_field": lambda m: _entry(m, "NY", 1).update(
        input="state_facts.NY.pension"
    ),
    "duplicate_id": lambda m: _entry(m, "NY", 1).update(id=_entry(m, "NY", 0)["id"]),
    "id_shared_with_line_convention": lambda m: _entry(m, "NY", 0).update(
        id=_form(m, "NY")["line_conventions"][0]["id"]
    ),
}


def test_shipped_manifest_passes_the_reader():
    """The unmodified manifest is accepted, so each refusal below is the mutation's."""
    _validate_conditional_facts(deepcopy(manifest_for(2025)))


@pytest.mark.parametrize("mutation", sorted(REFUSED))
def test_reader_refuses_malformed_reported_when(mutation):
    """Every declaration outside the closed schema is refused at load."""
    manifest = deepcopy(manifest_for(2025))
    REFUSED[mutation](manifest)
    with pytest.raises((ValueError, KeyError)):
        _validate_conditional_facts(manifest)


def test_present_reads_the_supplied_raw_value(monkeypatch):
    """``present`` holds only for an input the caller supplied non-null."""
    manifest = deepcopy(manifest_for(2025))
    form = _form(manifest, "NY")
    form["reported_when"] = [
        {
            "id": "ny.test.ctc_count_given",
            "input": "",
            "value": "given",
            "message": "Given.",
            "when": {"present": "ctc-dependent-count"},
        }
    ]
    _validate_conditional_facts(manifest)
    monkeypatch.setattr(state_facts, "jurisdiction_form", lambda *_: form)
    row = FactRow(year=2025, state="NY", status="Single", engine="graph")
    inputs = {"num_ctc_dependents": 0}

    def ids(present: set[str]) -> list[str]:
        records = recorded_assumptions(row, {}, inputs, (), frozenset(present))
        return [record.id for record in records]

    assert ids({"num_ctc_dependents"}) == ["ny.test.ctc_count_given"]
    assert ids(set()) == []
