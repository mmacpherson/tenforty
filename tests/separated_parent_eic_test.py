"""Structural comparisons for the two section 32(d)(2)(B) routes."""

import calendar
import csv
import hashlib
from pathlib import Path

import pytest

import tenforty as tf

pytestmark = pytest.mark.requires_graph

PARENT = dict(
    backend="graph",
    filing_status="Married/Sep",
    num_dependents=1,
    num_eitc_children=1,
    eitc_eligible=True,
    w2_income=20_000,
)
DOCUMENT = dict(
    apart_last_six_months=False,
    separation_agreement_or_decree=True,
    separate_homes_at_year_end=True,
)
BAR = dict(apart_last_six_months=False, separation_agreement_or_decree=False)
NOTICE = "federal.schedule_eic.separate_parent"


@pytest.mark.parametrize("year", [2024, 2025])
def test_unanswered_credit_does_not_assume_a_route(year):
    """No separation route has been asserted when all EIC fields are omitted."""
    result = tf.evaluate_return(
        year=year, filing_status="Married/Sep", w2_income=20000, num_dependents=1
    )
    assert result.federal_earned_income_credit is None
    (record,) = (a for a in result.assumptions if a.id == NOTICE)
    assert record.value == "undetermined"
    assert record.input_path == "eitc_eligible"


@pytest.mark.parametrize("year", [2024, 2025])
def test_qualifying_parent_uses_nonjoint_column(year):
    """Separating in June does not imply living apart for the whole year."""
    facts = PARENT | dict(year=year)
    reference = tf.evaluate_return(**(facts | dict(filing_status="Single")))
    assert reference.federal_earned_income_credit > 0
    for response, route in [
        (dict(apart_last_six_months=True, lived_with_spouse=True), "apart"),
        (DOCUMENT, "document"),
    ]:
        result = tf.evaluate_return(**facts, **response)
        assert (
            result.federal_earned_income_credit
            == reference.federal_earned_income_credit
        )
        (record,) = [r for r in result.assumptions if r.id == NOTICE]
        assert record.value == route
        if route == "document":
            assert "121(d)(3)(C)" in record.text and "Publication 596" in record.text


@pytest.mark.parametrize("year", [2024, 2025])
def test_negative_and_missing_answers(year):
    """A negative settles the test only if neither path is open."""
    facts = PARENT | dict(year=year)
    for response, reason in [
        (BAR, "barred"),
        (DOCUMENT | dict(separate_homes_at_year_end=False), "barred"),
        (dict(num_eitc_children=0), "no_child"),
    ]:
        result = tf.evaluate_return(**(facts | response))
        assert result.federal_earned_income_credit == 0
        assert any(r.id == NOTICE and r.value == reason for r in result.assumptions)
    for response, path in [
        ({}, "apart_last_six_months"),
        (dict(apart_last_six_months=False), "separation_agreement_or_decree"),
        (
            dict(apart_last_six_months=False, separation_agreement_or_decree=True),
            "separate_homes_at_year_end",
        ),
    ]:
        result = tf.evaluate_return(**facts, **response)
        assert result.federal_earned_income_credit is None
        assert any(r.id == NOTICE and r.input_path == path for r in result.assumptions)
    for no_credit in [
        dict(w2_income=150000),
        dict(taxable_interest=20000),
        dict(w2_income=0),
    ]:
        assert (
            tf.evaluate_return(**(facts | no_credit)).federal_earned_income_credit == 0
        )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", "CA IL MA MI NJ NY OR IA ME".split())
def test_separate_parent_notice_in_batch(year, state):
    """Both a possible and a positive federal EIC can matter for a state notice."""
    facts = PARENT | dict(year=year, state=state, allow_unvalidated=True)
    if state == "IA" and year == 2025:
        facts["state_facts"] = tf.state_facts.IA(
            county=77,
            district=1737,
            partner_senior=False,
            partner_income=0,
            partner_taxable=0,
        )
    batch = tf.evaluate_returns(**facts, apart_last_six_months=[None, True], mode="zip")
    for i, answer in enumerate((None, True)):
        row = tf.evaluate_return(**facts, apart_last_six_months=answer)
        assert any(
            r.state == state and "earned_income_credit" in r.id for r in row.assumptions
        )
        assert (row.federal_earned_income_credit is None) == (answer is None)
        assert [
            tf.Assumption.from_json(x) for x in batch["assumptions"].to_list()[i]
        ] == list(row.assumptions)


@pytest.mark.parametrize("year", [2024, 2025])
def test_virginia_uses_federal_earnings(year):
    """Schedule ADJ line 14 uses only the separate filer's qualifying earnings."""
    result = tf.evaluate_return(year=year, state="VA", **PARENT, **DOCUMENT)
    assert any(
        r.id == "va.schedule_adj.separate_federal_earnings" for r in result.assumptions
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_rates_and_solve_keep_the_same_separation_facts(year):
    """Wiring round trip only. The target is from the forward call."""
    facts = PARENT | dict(year=year)
    facts.pop("backend")
    line = "federal_earned_income_credit"
    with pytest.raises(tf.UnsupportedInputError) as exc:
        tf.marginal_rate(output=line, **facts)
    assert exc.value.identifier == "apart_last_six_months"
    assert tf.marginal_rate(output=line, **facts, **DOCUMENT) == tf.marginal_rate(
        output=line, **facts, apart_last_six_months=True
    )
    for state in ("OH", "VA"):
        options = facts | DOCUMENT | dict(state=state, w2_income=37000)
        target = tf.evaluate_return(**options).state_total_tax
        income = tf.solve_for_income(
            **options, target_tax=target, output="state_total_tax"
        )
        assert (
            tf.evaluate_return(**(options | dict(w2_income=income))).state_total_tax
            == target
        )


CASES = Path(__file__).parent / "fixtures" / "separated-parent-eic" / "cases.csv"

STATUS = {
    "married_separate": "Married/Sep",
    "single": "Single",
    "head_of_household": "Head_of_House",
    "married_joint": "Married/Joint",
}


def _request(r, reading=""):
    """Translate household facts. A document contrast supplies the opposite answer."""
    y = int(r["year"])
    status = r[reading + "filing_status"] if reading else r["filing_status_used"]
    days = r["days_child_lived_with_filer"]
    n = (
        None
        if not days
        else int(r["children"])
        if float(days) * 2 > 365 + calendar.isleap(y)
        else 0
    )
    facts = dict(
        year=y,
        filing_status=STATUS[status],
        num_eitc_children=n,
        eitc_eligible=True,
        w2_income=float(r["wages"]) + float(r["spouse_wages_on_return"]),
        taxable_interest=float(r["taxable_interest"]),
    )
    if status == "married_separate":
        apart = r["days_shared_home_last_6"]
        docs = [
            r[k]
            for k in (
                "decree_separate_maintenance",
                "written_separation_agreement",
                "decree_other_than_divorce",
            )
        ]
        facts.update(
            apart_last_six_months=None if not apart else int(apart) == 0,
            separation_agreement_or_decree=None if "" in docs else "1" in docs,
            separate_homes_at_year_end=r["shared_home_at_year_end"] == "0",
        )
        if reading:
            variant = r[reading + "id"]
            if variant.startswith("JUL1"):
                facts["apart_last_six_months"] = variant == "JUL1-A"
            if variant in ("ORD-A", "AGR-B"):
                facts["separation_agreement_or_decree"] = False
    return facts


def test_evidence_inventory():
    """Keep both years and the separately reserved 2026 cases byte-identical."""
    assert (
        hashlib.sha256(CASES.read_bytes()).hexdigest()
        == "29e0266a45ecbe5b68da1529177f68e8a614fee205f813075abd33cc5801fe8c"
    )


@pytest.mark.parametrize(
    "row",
    [
        r
        for r in csv.DictReader(CASES.read_text().splitlines())
        if r["year"] in ("2024", "2025")
    ],
    ids=lambda r: r["id"],
)
def test_independent_separated_parent_credit(row):
    """Compare the primary entry, unresolved facts and both explicit completions."""
    for prefix in ("", "reading_a_", "reading_b_"):
        if prefix and not row[prefix + "id"]:
            continue
        if not prefix and not row["credit_amount"] and row["reading_a_id"]:
            continue
        expected = row[prefix + "credit_amount"]
        result = tf.evaluate_return(**_request(row, prefix))
        assert result.federal_earned_income_credit == (
            int(expected) if expected else None
        ), prefix
        assert result.federal_adjusted_gross_income == float(row["agi"])
