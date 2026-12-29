"""Independent Indiana itemizer and activity cases. See in-2026/itemizers/evidence.md."""

import csv
import hashlib
from decimal import Decimal
from itertools import product

import pytest

from tenforty import FederalItemized
from tests.in_resident_2026_test import FILE, STATUS, _evaluate, _missing

pytestmark = pytest.mark.requires_graph
SOURCE = FILE.parent / "itemizers/cases.csv"
with SOURCE.open() as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row, *, allocation=None, transfer=None, placement=None):
    """Translate the 27 source columns. Election arguments come from each scenario."""

    def money(key):
        return Decimal((row[key] or "0").split()[0])

    status = row["status"]
    joint = status == "J"
    wages = money("W_filer") + money("W_spouse")
    children = int(row["children_age8"])
    ordinary = {
        "standard": "Standard",
        "itemize (elected)": "Itemized",
        "UNKNOWN": None,
    }[row["federal_election"]]
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=wages,
        standard_or_itemized=ordinary,
        taxable_interest=0,
        tax_exempt_interest=0,
        unemployment_compensation=0,
        social_security_benefits=0,
        num_dependents=children,
        num_ctc_dependents=children,
        num_eitc_children=children,
        filer_65_or_older=False,
        spouse_65_or_older=False,
        filer_blind=False,
        lived_with_spouse=True if status == "M" else None,
        eitc_eligible=status != "M",
    )
    county = {"Marion": 49, "Hamilton": 29, "": None}
    state = dict(
        filer_county=county[row["county_filer_jan1"]],
        spouse_county=county[row["county_spouse_jan1"]],
        filer_wages=money("W_filer") if joint else None,
        treasury_interest=0,
        qualifying_children=children,
        dependent_kind="child" if children else None,
        first_year=0,
        ohio=0,
        acquired_after_2011=None,
        bank_owner=None,
        treasury_owner=None,
        unemployment_owner=None,
        ss_owner=None,
        joint_elders_lived_together=None,
        perry_ky_credit=False,
        rent=money("rent_paid"),
        property_tax=money("property_tax_paid"),
        joint_housing=row["home_ownership"]
        in ("each spouse owns/pays half", "joint renters"),
        allocation=allocation,
        transfer=transfer,
        dependent_placement=placement,
    )
    profits = {}
    for item in row["items"].split("; "):
        if item == "none":
            continue
        source, amount, owner = item.split(" ", 2)
        holder = {
            "owner=filer": "f",
            "owner=spouse": "s",
            "owner=both equally": "j",
            "owner=UNKNOWN": None,
        }[owner]
        if source == "SchC":
            profits[holder] = Decimal(amount)
        elif source == "rent(SchE)":
            federal["rental_income"] = Decimal(amount)
            state.update(rental_owner=holder, rental_loss_allowed=True)
        else:
            assert source == "prize"
            federal["schedule_1_income"] = Decimal(amount)
            state.update(prize_owner=holder, prize_non_earned=True)
    if profits:
        if joint and None not in profits:
            federal.update(
                filer_self_employment_income=profits.get("f", 0),
                spouse_self_employment_income=profits.get("s", 0),
                filer_social_security_wages=money("W_filer"),
                spouse_social_security_wages=money("W_spouse"),
            )
        else:
            federal["self_employment_income"] = sum(profits.values())
        state["business_expenses"] = next(
            (
                kind
                for key, kind in (
                    ("schC_state_income_tax_in_expenses", "state_income_tax"),
                    ("schC_business_personal_property_tax", "personal_property_tax"),
                    ("schC_bonus_depreciation", "bonus_depreciation"),
                )
                if money(key)
            ),
            "none",
        )
    if ordinary == "Itemized":
        gifts = money("cash_gifts_public_charity")
        # The only gift cases have wages alone. Schedule A takes the allowable amount.
        assert not gifts or row["items"] == "none"
        other = money("mortgage_interest") + max(0, gifts - wages * Decimal("0.005"))
        federal.update(
            state_and_local_taxes=money("state_county_income_tax_paid_2026")
            + state["property_tax"],
            federal_itemized=FederalItemized(regular_tax=other, amt=other),
        )
    return federal, state


def test_source():
    """Preserve the delivered rows and their draft dependencies."""
    assert (
        hashlib.sha256(SOURCE.read_bytes()).hexdigest()
        == "d47719ca278bb17becbf12d7212886eaa3218f16239593cd760a80262ee29f54"
    )
    assert len(ROWS) == 221
    assert sum(bool(r["prov_columns"]) for r in ROWS) == 76


COMMON = dict(
    fed_11a="fed_agi_11a",
    fed_12e="fed_12e",
    fed_27a="fed_eic_27a",
    se_f_13="se_f_13",
    se_s_13="se_s_13",
    in_s2_1="sch2_l1_renter",
    in_s2_2="sch2_l2_homeowner",
    in_s3_1="sch3_l1",
    in_s3_2="sch3_l2",
    in_s3_3="sch3_l3",
    in_s5_6="sch5_l6",
    it40_12="it40_l12",
    it40_14="it40_l14",
) | {f"it40_{n}": f"it40_l{n}" for n in range(1, 9)}
SETTLEMENT = dict(
    it40_9="it40_l9",
    it40_11="it40_l11_tax_before_credits",
    it40_16="it40_l16",
    it40_21="it40_l21_refund",
    it40_23="it40_l23",
    it40_26="it40_l26_owed",
    net_liability="net_after_all_credits",
)


def _compare(row, values, mapping):
    for key, line in mapping.items():
        if row[key]:
            expected = Decimal(row[key].removeprefix("PROV_"))
            assert values[line] == pytest.approx(float(expected), abs=1e-8, rel=0), (
                row["id"],
                key,
            )


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_indiana(row):
    """PROV_ cells check draft wiring only. IT-40 lines 1-11 have final sources."""
    if row["schC_state_income_tax_in_expenses"] or row["schC_bonus_depreciation"]:
        _missing(_request(row), "business_expenses")
        return
    if row["item_ownership_known"] == "no":
        field = {
            "SchC": "business_owner",
            "rent(SchE)": "rental_owner",
            "prize": "prize_owner",
        }[row["items"].split()[0]]
        _missing(_request(row), field)
        return
    if row["federal_election_known"] == "no":
        _missing(_request(row), "standard_or_itemized")
        return
    if row["county_spouse_jan1"] != "Hamilton":
        values = _evaluate(*_request(row))
        _compare(
            row,
            values,
            COMMON | SETTLEMENT | dict(ct40_1A="ct40_1A", ct40_3A="ct40_3A"),
        )
        return
    for (choice, label), (transfer, election) in product(
        (("owner", "own"), ("equal", "eq")), ((True, "take"), (False, "decl"))
    ):
        suffix = label + "_" + election
        prefix = "ct_" + suffix + "_"
        placements = ["minimum"]
        if row["children_age8"] == "1":
            placements.extend(["AA", "AB", "BA", "BB"])
        for placement in placements:
            values = _evaluate(
                *_request(
                    row, allocation=choice, transfer=transfer, placement=placement
                )
            )
            if placement != "minimum":
                alternatives = dict(
                    pair.split(":")
                    for pair in row[prefix + "all_placements"].split(";")
                )
                assert values["ct40_7"] == int(alternatives[placement])
                if placement != row[prefix + "placement"]:
                    continue
            elif row[prefix + "all_placements"]:
                # Tied minima need not have the same pre-transfer columns.
                _compare(row, values, {prefix + "7": "ct40_7"})
                continue
            _compare(row, values, COMMON)
            _compare(
                row,
                values,
                {key + "_" + suffix: line for key, line in SETTLEMENT.items()},
            )
            _compare(
                row,
                values,
                {prefix + k: "ct40_" + k for k in ("1A", "1B", "3A", "3B", "7")},
            )
            _compare(
                row,
                values,
                {prefix + "1A_unrounded": "raw_a", prefix + "1B_unrounded": "raw_b"},
            )


@pytest.mark.parametrize(
    ("case", "key"),
    [
        ("G3-A-C10000-f", "allocation"),
        ("G3-A-C10000-f", "transfer"),
        ("G3-A-C10000-f", "business_expenses"),
        ("G3-A-CP1-child-own3-itm", "dependent_placement"),
        ("G3-A-R-8000-f", "rental_loss_allowed"),
        ("G3-A-P5000-f", "prize_non_earned"),
    ],
)
def test_activity_requires_facts(case, key):
    """Refuse the missing election or classification before computation."""
    row = next(r for r in ROWS if r["id"] == case)
    f, s = _request(row, allocation="owner", transfer=False, placement="AA")
    _missing((f, s | {key: None}), key)
