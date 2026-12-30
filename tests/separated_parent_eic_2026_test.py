"""Private line 27a. See fixtures/separated-parent-eic/evidence.md."""

import csv
from dataclasses import replace
from itertools import product

import pytest
from pydantic import ValidationError

import tenforty as tf
from tests import in_resident_2026_test as indiana
from tests import nj_2026_test as jersey
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.development_projection import (
    _evaluate_prepared,
    _prepare_projection,
    _year,
    project_2026,
    projected_marginal_rate,
)
from tests.separated_parent_eic_test import CASES, DOCUMENT, NOTICE, PARENT, _request

pytestmark = pytest.mark.requires_graph
PARENT26 = PARENT | {"year": 2026}
ROWS = [
    r for r in csv.DictReader(CASES.read_text().splitlines()) if r["year"] == "2026"
]


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_independent_credit(row):
    """Check the populated primary, unresolved facts and both explicit alternatives."""
    assert len(ROWS) == 78
    for prefix in ("", "reading_a_", "reading_b_"):
        if prefix and not row[prefix + "id"]:
            continue
        if not prefix and not row["credit_amount"] and row["reading_a_id"]:
            continue
        expected = row[prefix + "credit_amount"]
        result = project_2026(**_request(row, prefix))
        assert result.federal_earned_income_credit == (
            int(expected) if expected else None
        ), prefix
        assert result.federal_adjusted_gross_income == float(row["agi"])


def test_separation_decision_and_record():
    """Compare routes and first missing facts with the released contract, not tax amounts."""
    answers = (None, False, True)
    for eligible, n, apart, doc, homes in product(
        answers, (None, 0, 1), answers, answers, answers
    ):
        v = PARENT | dict(
            num_eitc_children=n,
            eitc_eligible=eligible,
            apart_last_six_months=apart,
            separation_agreement_or_decree=doc,
            separate_homes_at_year_end=homes,
        )
        old = tf.evaluate_return(year=2025, **v)
        new = project_2026(year=2026, **v)
        assert [a for a in new.assumptions if a.id == NOTICE] == [
            a for a in old.assumptions if a.id == NOTICE
        ], v
        assert (new.federal_earned_income_credit is None) == (
            old.federal_earned_income_credit is None
        ), v
        assert (new.federal_earned_income_credit == 0) == (
            old.federal_earned_income_credit == 0
        ), v


def test_limits_and_rates():
    """A decisive income screen does not ask for a separation answer."""
    for update in (dict(w2_income=100000), dict(taxable_interest=13000)):
        result = project_2026(**(PARENT26 | update))
        assert result.federal_earned_income_credit == 0
        assert not any(a.id == NOTICE for a in result.assumptions)
    line = "federal_earned_income_credit"
    assert projected_marginal_rate(
        **PARENT26, **DOCUMENT, output=line
    ) == projected_marginal_rate(**PARENT26, apart_last_six_months=True, output=line)
    with pytest.raises(ValidationError, match="2026"):
        tf.evaluate_return(**PARENT26, **DOCUMENT, allow_unvalidated=True)


@pytest.mark.parametrize(
    "state,case,key,credit",
    [
        (indiana, "IN1-M-15000", "fed_eic_27a", "in_eic_A3"),
        (jersey, "NJ26-C1-M-W21000", "fed_eic", "l58"),
    ],
)
def test_state_transfer(state, case, key, credit):
    """Structural only. Vary Rule 3 on a separate wage return with a qualifying child."""
    row = next(r for r in state.ROWS if r.get("id", r.get("case_id")) == case)
    f, s = state._request(row)
    f.update(eitc_eligible=True, num_eitc_children=1)
    if state is indiana:
        f.update(num_dependents=1, num_ctc_dependents=1)
        s.update(dependent_kind="child", qualifying_children=1)
    with pytest.raises(DevelopmentRefusalError) as missing:
        state._evaluate(f, s)
    assert missing.value.field == "apart_last_six_months"
    apart = state._evaluate(f | dict(apart_last_six_months=True), s)
    doc = state._evaluate(f | DOCUMENT, s)
    assert (
        apart[key]
        == doc[key]
        == project_2026(**f, **DOCUMENT).federal_earned_income_credit
        > 0
    )
    assert apart[credit] > 0
    if state is jersey:
        assert doc[credit] == 0
        with pytest.raises(DevelopmentRefusalError) as missing:
            state._evaluate(
                f
                | dict(
                    separation_agreement_or_decree=True, separate_homes_at_year_end=True
                ),
                s,
            )
        assert missing.value.field == "apart_last_six_months"
    else:
        assert doc[credit] == apart[credit]


def test_graph_gates_both_the_credit_and_the_schedule_8812_offset():
    """Structural. Hold the general eligibility input open for every Rule 3 branch."""
    _, _, base = _prepare_projection(**(PARENT26 | {"w2_income": 15000}), **DOCUMENT)
    for children, apart, agreement, homes in product((0, 1), repeat=4):
        inputs = base.node_inputs | dict(
            refunds_Apart=apart,
            refunds_Agreement=agreement,
            refunds_Homes=homes,
            refunds_EICChildren=children,
            refunds_Barred=0,
        )
        lines = _evaluate_prepared(
            _year(),
            replace(base, node_inputs=inputs),
            additional_outputs={
                "credit": "refunds_L27a_eic",
                "offset": "refunds_L24_offset",
                "before": "refunds_BeforeBar",
            },
        )
        assert lines["before"] > 0
        allowed = children and (apart or (agreement and homes))
        assert lines["offset"] == lines["credit"] == (lines["before"] if allowed else 0)


def test_nj_separate_age_only_cannot_replace_a_qualifying_child():
    """Bypass the state adapter. A live childless lookup cannot open NJ line 58."""
    _, _, base = _prepare_projection(
        **(PARENT26 | dict(num_dependents=0, num_eitc_children=0, w2_income=15000)),
        apart_last_six_months=True,
    )
    lines = _evaluate_prepared(
        _year(),
        replace(base, node_inputs=base.node_inputs | {"nj_1040_AgeOnly": 1}),
        additional_outputs={"lookup": "refunds_BeforeBar", "credit": "nj_1040_L58_eic"},
    )
    assert lines["lookup"] > 0
    assert lines["credit"] == 0
