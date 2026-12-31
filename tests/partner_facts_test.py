"""Structural omission checks. Compare completions, never use them as tax oracles."""

from itertools import product

import pytest

import tenforty as tf
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.iowa_2026 import evaluate_iowa
from tests.ga_resident_2025_test import _run as georgia
from tests.ia_resident_2025_test import _run as iowa

pytestmark = pytest.mark.requires_graph
SEPARATE = {"filing_status": "Married/Sep"}
LOSS = "ia.41_145.no_partner_loss"
LOCATION = dict(county=77, district=1737)
ERRORS = (tf.UnsupportedInputError, DevelopmentRefusalError)


def _ia(year, wages, senior, once, *, capped=True, **other):
    federal = SEPARATE | dict(
        year=year, w2_income=wages, eitc_eligible=False, filer_65_or_older=senior
    )
    state = dict(senior_dec31=senior, **other)
    if not capped:
        if year == 2025:
            state["cap_deduction"] = False
        else:
            state["addback"] = "IA_ADDBACK_FULL"
    if not senior:
        state["partner_senior"] = False
    if year == 2025:
        result = iowa(federal, LOCATION | state | dict(round_once=once))
        return result.model_dump(exclude={"assumptions"}), {
            r.id for r in result.assumptions
        }
    if "column_b" in state:
        state["worksheet_column"] = "B" if state.pop("column_b") else "A"
    result = evaluate_iowa(
        federal,
        state
        | dict(
            resident=True, county="77", district="1737", rounding="W2" if once else "W1"
        ),
    )
    records = result.pop("readings")
    return result, records


def test_claimable_interest_needs_spouse_amounts():
    """A reduced federal deduction leaves tax at income below the Iowa exemption."""
    f = SEPARATE | dict(
        year=2025, filer_claimable_as_dependent=True, taxable_interest=8500
    )
    s = LOCATION | dict(partner_senior=False, treasury=0)
    for extra, key in [
        ({}, "partner_income"),
        ({"partner_income": 30000}, "partner_taxable"),
        ({"partner_taxable": 0}, "partner_income"),
    ]:
        with pytest.raises(tf.UnsupportedInputError) as error:
            iowa(f, s | extra)
        assert error.value.identifier == "state_facts.IA." + key
    assert (
        iowa(f, s | dict(partner_income=0, partner_taxable=0)).state_total_tax
        != iowa(
            f, s | dict(partner_income=30000, partner_taxable=14250)
        ).state_total_tax
    )


@pytest.mark.parametrize(
    "year,senior,once", list(product((2025, 2026), (False, True), (False, True)))
)
@pytest.mark.parametrize("capped", (True, False))
def test_spouse_income_sweep(year, senior, once, capped):
    """Both worksheet columns, signed line 4, exemption and alternate thresholds."""

    def run(w, **kw):
        return _ia(year, w, senior, once, capped=capped, **kw)

    deduction = 15750 + 1600 * senior if year == 2025 else 16100 + 1650 * senior
    for wages in (
        0,
        5000,
        9000,
        10000,
        12000,
        13499,
        13500,
        13501,
        18000,
        26000,
        32000,
        50000,
        150000,
    ):
        # Worksheet 41-145 starts with signed line 4 plus the chosen add-back.
        adjusted = wages - deduction + (min(wages, deduction) if capped else deduction)
        try:
            omitted, records = run(wages)
        except ERRORS as exc:
            assert (
                getattr(exc, "field", None) == "partner_income"
                or getattr(exc, "identifier", None) == "state_facts.IA.partner_income"
            )
            # The private projection also reports the signed share.
            assert (year == 2026 and adjusted < 0) or 0 < adjusted < (
                150000 if senior else 13500
            )
            continue
        assert (LOSS in records) == (wages > deduction)
        for income in {
            -40000,
            -1,
            0,
            5000,
            10000,
            30000,
            150000,
            *(
                t + d - adjusted
                for t in (9000, 13500, 24000, 32000)
                for d in (-1, 0, 1)
            ),
        }:
            for taxable, second in product((income, income - 20000), (False, True)):
                pair = dict(
                    partner_income=income, partner_taxable=taxable, column_b=second
                )
                if year == 2026 and not capped and income < 0:
                    with pytest.raises(DevelopmentRefusalError) as error:
                        run(wages, **pair)
                    assert error.value.field == "partner_income"
                    continue
                full, stated = run(wages, **pair)
                assert LOSS not in stated
                if income >= 0 or LOSS not in records:
                    assert omitted == {k: full[k] for k in omitted}, (wages, pair)
    if senior:
        known = dict(partner_income=50000, partner_taxable=35000, column_b=False)
        assert (
            run(50000, partner_senior=True, **known)
            == run(50000, **known)
            == run(50000, partner_senior=False, **known)
        )


@pytest.mark.parametrize("wages", (0, 5000, 12000, 12001, 15000, 19999, 20000, 50000))
def test_georgia_partner_limits(wages):
    """Omitting the joint limit is safe only if every completion agrees."""
    for itemize, claim in product((True, False), repeat=2):
        f = SEPARATE | dict(
            year=2025,
            w2_income=wages,
            standard_or_itemized="Itemized" if itemize else "Standard",
        )
        s = dict(low_income_credit=claim)
        if not itemize:
            with pytest.raises(tf.UnsupportedInputError) as err:
                georgia(f, s)
            assert err.value.identifier == "state_facts.GA.spouse_itemizes"
            s["spouse_itemizes"] = False
        try:
            v = georgia(f, s)
        except tf.UnsupportedInputError as exc:
            assert exc.identifier == "state_facts.GA.low_credit_joint_limit"
            assert (
                georgia(f, s | dict(low_credit_joint_limit=0)).state_total_tax
                != georgia(f, s | dict(low_credit_joint_limit=100)).state_total_tax
            )
        else:
            for limit, election in product(
                (0, 1, 5, 26, 100), (True, False) if itemize else (False,)
            ):
                assert v == georgia(
                    f, s | dict(low_credit_joint_limit=limit, spouse_itemizes=election)
                )


@pytest.mark.parametrize("year", (2025, 2026))
@pytest.mark.parametrize("capped", (True, False))
def test_small_addback_and_lost_exemption(year, capped):
    """A spouse's positive taxable income can give a share even on a loss."""
    for adjusted, other in [(5000, 15000), (10000, 5000), (12000, 10000)]:
        # Below the standard deduction D the capped worksheet starts at 2W - D.
        deduction = 15750 if year == 2025 else 16100
        wages = (adjusted + deduction) // 2 if capped else adjusted
        with pytest.raises(ERRORS, match="partner_income"):
            _ia(year, wages, False, False, capped=capped)
        shares = [
            _ia(
                year,
                wages,
                False,
                False,
                capped=capped,
                partner_income=other,
                partner_taxable=value,
                column_b=False,
            )[0]
            for value in (other - 20000, other)
        ]
        assert shares[0] != shares[1]


def test_only_losses_affect_ordinary_wages():
    """The recorded exception can matter even above both exemption thresholds."""
    v, records = _ia(2025, 50000, False, False)
    assert LOSS in records
    loss, records = _ia(
        2025,
        50000,
        False,
        False,
        partner_income=-40000,
        partner_taxable=-55750,
        column_b=False,
    )
    assert v != loss and LOSS not in records
    for once in (True, False):
        _, records = _ia(2025, 16000, False, once)
        assert LOSS not in records
