"""Public attribution of outstanding IRS checks, independent of tax values."""

import warnings

import pytest

import tenforty as tf
from tenforty.federal import projection, provisional

pytestmark = pytest.mark.requires_graph
PREFIX = "federal.provisional."


def checks(result):
    """Check that callers can use the stable catalog name without parsing prose."""
    records = [a for a in result.assumptions if a.id.startswith(PREFIX)]
    assert len(records) == len({a.id for a in records})
    for a in records:
        assert a.id == PREFIX + a.value
        assert a.input_path is a.state is None
        assert (
            "draft IRS" in a.text
            and "2026" in a.text
            and "https://www.irs.gov/" in a.text
        )
    return {a.value for a in records}


@pytest.mark.parametrize(
    "facts,extra",
    [
        ({}, set()),
        (dict(w2_income=0), set()),
        (dict(w2_income=499999.99), set()),
        (dict(w2_income=500000), set()),
        (dict(w2_income=500000.01), {"BaseAMT"}),
        (dict(w2_income=1000000, filing_status="Married/Joint"), set()),
        (dict(w2_income=1000000.01, filing_status="Married/Joint"), {"BaseAMT"}),
        (
            dict(
                w2_income=85000, qualified_dividends=1000, long_term_capital_gains=1000
            ),
            set(),
        ),
        (dict(short_term_capital_gains=-500, long_term_capital_gains=500), set()),
        (dict(social_security_benefits=1000), {"SocialSecurityWorksheet"}),
        (dict(pensions=5000, taxable_pensions=4000), {"DistributionLines"}),
        (dict(self_employment_income=5000), {"BusinessDeduction"}),
        (
            dict(w2_income=300000, self_employment_income=5000, qbi_is_sstb=False),
            {"BusinessPhaseIn", "InvestmentNIIT"},
        ),
        (
            dict(long_term_capital_gains=200000, collectibles_gain=1000),
            {
                "ScheduleDWorksheet",
                "BaseAMT",
                "PreferentialAMT",
                "InvestmentNIIT",
                "GainNIIT",
            },
        ),
        (dict(incentive_stock_option_gains=200000), {"BaseAMT"}),
        (dict(state_and_local_taxes=1), {"ItemizedWorksheet"}),
        (dict(state_and_local_taxes=30000), {"ItemizedWorksheet"}),
        (dict(standard_or_itemized="Standard", state_and_local_taxes=1000), set()),
        (dict(num_dependents=1), {"ChildCreditLimit"}),
        (
            dict(num_dependents=1, num_eitc_children=2, eitc_eligible=True),
            {"ChildCreditLimit", "EICLookup"},
        ),
        (dict(num_eitc_children=2, eitc_eligible=False), set()),
        (
            dict(w2_income=10000, filer_claimable_as_dependent=True),
            {"DependentDeduction"},
        ),
    ],
)
def test_actual_worksheets(facts, extra):
    """A zero credit can depend on a worksheet, and an unused worksheet is silent."""
    result = tf.evaluate_return(**(dict(year=2026, w2_income=60000) | facts))
    assert checks(result) == {"OrdinaryRoute"} | extra
    ordinary = next(a for a in result.assumptions if a.value == "OrdinaryRoute")
    assert "November 24, 2026" in ordinary.text and "line 16" in ordinary.text


def test_retire_one_check(monkeypatch):
    """The authenticated catalog, not the edition descriptions, governs retirement."""
    coverage = projection._year().coverage
    catalog = coverage["provisional_items"]
    assert {item["id"] for item in catalog} <= provisional.SOURCES.keys()
    args = dict(
        year=2026, w2_income=30000, social_security_benefits=1000, num_dependents=1
    )
    before = tf.evaluate_return(**args)
    monkeypatch.setitem(
        coverage,
        "provisional_items",
        [i for i in catalog if i["id"] != "SocialSecurityWorksheet"],
    )
    after = tf.evaluate_return(**args)
    assert checks(before) - checks(after) == {"SocialSecurityWorksheet"}
    assert after.assumptions == tuple(
        a for a in before.assumptions if a.value != "SocialSecurityWorksheet"
    )


def test_mixed_batch_uses_scalar_records():
    """Keep the canonical records specific to each batch row."""
    facts = dict(year=2026, w2_income=45000, state="WA")
    amounts = [0, 10000]
    rows = tf.evaluate_returns(**facts, social_security_benefits=amounts)
    for amount, encoded in zip(amounts, rows["assumptions"], strict=True):
        scalar = tf.evaluate_return(**facts, social_security_benefits=amount)
        assert list(encoded) == [a.to_json() for a in scalar.assumptions]


@pytest.mark.parametrize(
    "call,kind,attr",
    [
        (tf.marginal_rate, tf.MarginalRateResult, "rate"),
        (tf.marginal_rates, tf.MarginalRatesResult, "rates"),
    ],
)
@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_rate_details_and_warning(call, kind, attr, year, monkeypatch):
    """Keep the default return type and warn once per successful provisional call."""
    facts = dict(year=year, w2_income=60000, state="WA")
    records = tf.evaluate_return(**facts).assumptions
    with warnings.catch_warnings(record=True) as emitted:
        warnings.simplefilter("always")
        plain = call(**facts)
    assert [w.category for w in emitted] == (
        [tf.ProvisionalRateWarning] if year == 2026 else []
    )
    if emitted:
        assert "with_assumptions=True" in str(emitted[0].message)
    calls = []
    original = projection._prepare_projection

    def track(*args, **kwargs):
        calls.append(1)
        return original(*args, **kwargs)

    monkeypatch.setattr(projection, "_prepare_projection", track)
    with warnings.catch_warnings():
        warnings.simplefilter("error", tf.ProvisionalRateWarning)
        detail = call(**facts, with_assumptions=True)
    assert isinstance(detail, kind) and getattr(detail, attr) == plain
    assert len(calls) == int(year == 2026)
    if year != 2026:
        assert not checks(detail)
        assert detail.assumptions == records
    else:
        assert set(records) <= set(detail.assumptions)
        assert "OrdinaryRoute" in checks(detail)


def test_direction_crosses_qbi_threshold():
    """At $201,750 before QBI the point uses 8995 and the wage direction enters 8995-A."""
    facts = dict(
        year=2026, w2_income=217750, self_employment_income=100, qbi_is_sstb=False
    )
    point = checks(tf.evaluate_return(**facts))
    assert "BusinessDeduction" in point and "BusinessPhaseIn" not in point
    assert checks(tf.marginal_rate(**facts, with_assumptions=True)) == point | {
        "BusinessPhaseIn"
    }
    assert (
        checks(
            tf.marginal_rate(**facts, wrt="tax_exempt_interest", with_assumptions=True)
        )
        == point
    )


def test_direction_enters_special_gain_worksheet():
    """A zero special component enters Schedule D only for the relevant directions."""
    facts = dict(
        year=2026, w2_income=35000, long_term_capital_gains=5000, with_assumptions=True
    )
    assert checks(tf.marginal_rate(**facts)) == {"OrdinaryRoute"}
    for axis in ("collectibles_gain", "unrecaptured_section_1250_gain"):
        assert checks(tf.marginal_rate(**facts, wrt=axis)) == {
            "OrdinaryRoute",
            "ScheduleDWorksheet",
        }
    assert "ScheduleDWorksheet" in checks(tf.marginal_rates(**facts))


def test_discovery_and_docstrings():
    """Explain the record and warning before a caller selects the year."""
    summary = tf.guide(year=2026).summary
    assert "Every 2026 result is provisional" in summary
    assert "November 24, 2026" in summary and "with_assumptions=True" in summary
    for call in (tf.marginal_rate, tf.marginal_rates):
        assert "ProvisionalRateWarning" in call.__doc__
    for call in (tf.evaluate_return, tf.evaluate_returns):
        assert "federal.provisional" in call.__doc__


def test_exemption_worksheet_boundary():
    """Form 6251 line 5 first falls when income increases above the threshold."""
    facts = dict(year=2026, w2_income=500000)
    assert checks(tf.evaluate_return(**facts)) == {"OrdinaryRoute"}
    assert checks(tf.marginal_rate(**facts, with_assumptions=True)) == {
        "OrdinaryRoute",
        "BaseAMT",
    }


def test_vector_reports_exact_union_of_scalar_directions():
    """Do not combine distinct perturbations into a fictitious new household."""
    facts = dict(
        year=2026,
        w2_income=200000,
        long_term_capital_gains=1000,
        short_term_capital_gains=-1000,
        with_assumptions=True,
    )
    vector = tf.marginal_rates(**facts)
    active = set()
    for name, value in vector.rates.items():
        if value is not None:
            scalar = tf.marginal_rate(**facts, wrt=name)
            assert scalar.rate == value
            active.update(checks(scalar))
    assert checks(vector) == active


@pytest.mark.parametrize("year", [2024, 2025])
def test_split_business_details_share_one_released_point(year, monkeypatch):
    """The opt-in rate uses the same split-business admission and convention records."""
    from tenforty.backends.graph import GraphBackend

    args = dict(
        year=year,
        filing_status="Married/Joint",
        w2_income=60000,
        filer_self_employment_income=5000,
        spouse_self_employment_income=1000,
        filer_social_security_wages=31000,
        spouse_social_security_wages=29000,
    )
    records = tf.evaluate_return(**args).assumptions
    old = tf.marginal_rates(**args)
    original = GraphBackend._create_evaluator
    calls = []

    def count(*args, **kwargs):
        calls.append(1)
        return original(*args, **kwargs)

    monkeypatch.setattr(GraphBackend, "_create_evaluator", count)
    detailed = tf.marginal_rates(**args, with_assumptions=True)
    assert calls == [1]
    assert detailed.rates == old
    assert detailed.assumptions == records


def test_record_editions_match_archived_irs_footers():
    """Check the dates printed on PDF page 2 after each draft cover.

    Forms print Created at lower right. The
    instructions and Pub 503 print the edition at lower left. The source
    inventory pins the downloaded bytes and the line in each retrieval log.
    """
    import csv
    from collections import defaultdict
    from datetime import datetime
    from pathlib import Path

    inventory = Path(__file__).parent / "fixtures" / "irs-draft-editions-2026.csv"
    editions = defaultdict(list)
    with inventory.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert len({r["sha256"] for r in rows}) == len(rows) == 12
    for row in rows:
        assert row["pdf_page"] == "2"
        assert row["url"].startswith("https://www.irs.gov/pub/irs-dft/")
        assert len(bytes.fromhex(row["sha256"])) == 32
        footer = row["footer"]
        fmt = "Created %m/%d/%y" if footer.startswith("Created") else "%b %d, %Y"
        date = datetime.strptime(footer, fmt)
        edition = f"{date:%B} {date.day}, {date.year}"
        for check in row["checks"].split():
            editions[check].append(f"{row['label']} ({edition})")
    assert {key: " and ".join(parts) for key, parts in editions.items()} == {
        key: description for key, (description, _) in provisional.SOURCES.items()
    }
