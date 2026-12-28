"""Keep the Form 461 trade test independent of the passive activity rules."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import (
    BusinessPolicy,
    CombinedFacts,
    WageOwners,
    result_2026,
)
from tests.fixtures.development_projection import project_2026
from tests.fixtures.ordinary_lines_2026 import ordinary_request

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/remaining-range-2026/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    RENTALS = [
        r
        for r in csv.DictReader(stream)
        if r["group"] == "C3" and r["in_rental_trade_or_business"] in ("yes", "no")
    ]


@pytest.fixture(scope="module")
def loaded():
    """Load the private development graph."""
    return load_development_year(2026)


@pytest.mark.parametrize("row", RENTALS, ids=lambda r: r["case_id"])
def test_classification(loaded, row):
    """Compare independent C3 totals and AGI only under the confirmed R2 reading."""
    assert len(RENTALS) == 8
    facts, v = ordinary_request(
        loaded,
        dict(
            status=row["in_status"],
            W=row["in_wages_total"],
            rental_income=row["in_passive_rental_net"],
        ),
    )
    with pytest.raises(DevelopmentRefusalError) as missing:
        project_2026(**v)
    assert missing.value.field == "rental_income"

    with pytest.raises(DevelopmentRefusalError) as passive_only:
        result_2026(loaded, facts, **v)
    assert passive_only.value.field == "rental_income"

    nonbusiness = row["in_rental_trade_or_business"] == "no"
    classified = replace(
        facts,
        confirmations={**facts.confirmations, "RentalNotBusiness461": nonbusiness},
    )
    if abs(v["rental_income"]) > 1_250_000:
        for error in (missing, passive_only):
            assert "ordinary amount range" in str(error.value)
        with pytest.raises(
            DevelopmentRefusalError, match="ordinary amount range"
        ) as limited:
            result_2026(loaded, classified, **v)
        assert limited.value.field == "rental_income"
        return

    for error in (missing, passive_only):
        assert "RentalNotBusiness461" in str(error.value)
    if not nonbusiness:
        assert Decimal(row["s1_8p"]) > 0
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, classified, **v)
        assert refusal.value.field == "rental_income"
    else:
        result = result_2026(loaded, classified, **v)
        assert result.federal_adjusted_gross_income == float(row["f1040_11a"])
        assert result.total_tax == float(row["f1040_24a"])


@pytest.mark.parametrize("status", ["S", "J", "M", "H", "Q"])
@pytest.mark.parametrize("offset", [Decimal("-0.01"), Decimal("0"), Decimal("0.01")])
@pytest.mark.parametrize(
    ("first", "second", "other"),
    [(0, 0, 0), (-100000, -50000, -5000), (20000, -10000, 0)],
)
def test_net_loss_screen(loaded, status, offset, first, second, other):
    """Employees cannot offset business losses and both business owners count."""
    joint = status == "J"
    threshold = 512000 if joint else 256000
    net = first + (second if joint else 0) + other
    facts, v = ordinary_request(
        loaded,
        dict(
            status=status,
            W="90000",
            rental_income=str(-threshold - net - offset),
            schedule_1_8z=str(other),
        ),
    )
    flags = dict(facts.confirmations)
    if other:
        flags["SignedLine9Verified"] = True
    if first:
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(
            loaded.coverage["business_extension"]["confirmations"], True
        )
        if joint:
            v.update(
                filer_self_employment_income=first,
                spouse_self_employment_income=second,
                filer_social_security_wages=90000,
                spouse_social_security_wages=0,
            )
        else:
            active["CoveredWagesEqualCappedBox1"] = True
            v.update(self_employment_income=first)
        facts = CombinedFacts(
            WageOwners(90000, 0 if joint else None, 0 if joint else None),
            ordinary=flags,
            business=BusinessPolicy(active, joint),
        )
    if offset > 0:
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, facts, **v)
        assert refusal.value.field == "rental_income"
    else:
        result_2026(loaded, facts, **v)


def test_unclassified_other_loss(loaded):
    """A rental exclusion cannot resolve another possible line 8 loss."""
    facts, v = ordinary_request(
        loaded,
        dict(status="S", W="90000", rental_income="-10000", schedule_1_8z="-256000.01"),
    )
    facts = replace(
        facts,
        confirmations={
            **facts.confirmations,
            "SignedLine9Verified": True,
            "RentalNotBusiness461": True,
        },
    )
    with pytest.raises(DevelopmentRefusalError) as refusal:
        result_2026(loaded, facts, **v)
    assert refusal.value.field == "schedule_1_income"
