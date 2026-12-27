"""Independent mixed Schedule C, investment income, deduction and credit cases."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.business_lines_2026 import (
    cell_value,
    phase_in_lines,
    phase_in_request,
)
from tests.fixtures.development_preparation import (
    SCALAR,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import AGE

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/active-business-2026/mixed"
ABS = 1e-8


@pytest.fixture(scope="module")
def loaded():
    """Use the checked development graph for both evaluation routes."""
    return load_development_year(2026)


with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


def _request(loaded, row):
    fields = {k.removeprefix("in_"): v for k, v in row.items() if k.startswith("in_")}
    fields.update(
        F_class="nonSSTB",
        mode=fields["election"],
        filer_box5=fields["w_f_box5"],
        filer_covered_wages=fields["w_f_box3"],
        spouse_box1=fields["w_s_box1"],
        spouse_box3=fields["w_s_box3"],
        spouse_box5=fields["w_s_box5"],
    )
    facts, args = phase_in_request(loaded, fields)
    args.update(
        qualified_tips=Decimal(fields["tips"]),
        qualified_overtime=Decimal(fields["overtime"]),
        vehicle_loan_interest=Decimal(fields["vehint"]),
        rental_income=Decimal(fields["P"]),
        schedule_1_income=Decimal(fields["N"]),
        collectibles_gain=Decimal(fields["C"]),
        unrecaptured_section_1250_gain=Decimal(fields["U"]),
        filer_65_or_older=fields["age_f"] == "65",
        spouse_65_or_older=fields["age_s"] == "65",
        filer_blind=fields["blind_f"] == "yes",
        spouse_blind=fields["blind_s"] == "yes",
        lived_with_spouse={"yes": False, "no": True, "": None}[fields["lived_apart"]],
    )
    return facts, args


def _nodes(row):
    extra = {
        "f8960_4a": "us_form_8960_L4a_combined",
        "f8960_4b": "us_form_8960_L4b_excluded",
        "sr_clw1": AGE["clw_1"],
        # Schedule 3 lines 1 and 6l are excluded. Only line 2 can remain.
        "sr_clw2": "us_schedule_3_L2_care",
        "sr_clw3": AGE["clw_3"],
        "s1a_39": "us_schedule_1a_L39_senior_excess",
    }
    cells = {}
    for key in row:
        k = key.removeprefix("PROV_")
        if k.startswith("sr_") and k.removeprefix("sr_").isdigit():
            k = "schr_" + k[3:]
        k = (
            k.replace("f8995a_A", "f8995a_")
            .replace("seF_", "seF_l")
            .replace("seB_", "seB_l")
            .replace("saltws_", "sw_")
            .replace("s68ws_", "idw_")
        )
        k = {
            "qbi_F_after": "qbiF_after_attrib",
            "qbi_B_after": "qbiB_after_attrib",
            "f8995_1i": "f8995_1i_c",
            "f8995_1ii": "f8995_1ii_c",
            "qbi_route_measure": "stat_ti_before_qbi",
            "itemized_amount": "sa_18",
            "sa_pre68": "sa_total_pre68",
        }.get(k, k)
        cells[key] = k
    bindings = phase_in_lines() | AGE | extra
    return {key: bindings[k] for key, k in cells.items() if row[key] and k in bindings}


@pytest.mark.parametrize("row", ROWS, ids=lambda row: "provisional-" + row["id"])
def test_mixed_lines(loaded, row):
    """Carry income through both deduction worksheets and the Schedule R limit."""
    facts, args = _request(loaded, row)
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    nodes = _nodes(row)
    assert {
        "f1040_11a",
        "f1040_13a",
        "PROV_f1040_13b",
        "PROV_f1040_15",
        "PROV_f1040_16",
        "PROV_f6251_11",
        "f8960_17",
        "PROV_f1040_24a",
    } <= nodes.keys()
    if row["sr_10"]:
        assert [row["sr_" + key] for key in ("13a", "13b", "13c")] == ["0"] * 3
        assert {f"sr_{i}" for i in (10, 12, 14, 15, 16, 17, 18, 19)} <= nodes.keys()
    if row["PROV_sr_22"]:
        assert {
            "sr_20",
            "PROV_sr_clw1",
            "PROV_sr_clw2",
            "PROV_sr_clw3",
            "PROV_sr_21",
            "PROV_sr_22",
        } <= nodes.keys()
    if row["PROV_f8995a_A24"]:
        assert "PROV_f8995a_A24" in nodes
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs=nodes | {"selected": "us_schedule_a_Selected"},
    )
    assert actual["selected"] == int(row["deduction_used"].startswith("Itemized"))
    for key in nodes:
        assert actual[key] == pytest.approx(cell_value(row[key]), abs=ABS, rel=0), key


def test_mixed_zip(loaded):
    """Check the age-credit transfers and both QSS phase-in rows in one batch."""
    assert len(ROWS) == 107
    assert sum(bool(r["PROV_sr_22"] and cell_value(r["PROV_sr_22"])) for r in ROWS) == 4
    requests = [_request(loaded, r) for r in ROWS]
    frame = evaluate_returns_2026(
        loaded,
        [facts for facts, _ in requests],
        mode="zip",
        **{
            k: [a.get(k, SCALAR.parameters[k].default) for _, a in requests]
            for k in {k for _, a in requests for k in a}
        },
    )
    for field, cell in (
        ("federal_total_tax", "PROV_f1040_24a"),
        ("federal_qbi_deduction", "PROV_f1040_13b"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [cell_value(r[cell]) for r in ROWS], abs=ABS, rel=0
        )


def test_business_schedule_r_uses_net_agi(loaded):
    """At wages of 11,050 the gross sum exceeds 12,500 but the SE deduction takes it back below."""
    facts, args = _request(
        loaded, next(r for r in ROWS if r["id"] == "3d-M-apart-age65-X0")
    )
    args.update(w2_income=11050, lived_with_spouse=None)
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(
            loaded,
            replace(facts, owners=replace(facts.owners, primary_box5=11050)),
            **args,
        )
    assert (error.value.stage, error.value.field) == ("evaluate", "lived_with_spouse")
    args.update(w2_income=11200)
    result_2026(
        loaded, replace(facts, owners=replace(facts.owners, primary_box5=11200)), **args
    )


def test_section_68_screen_uses_qbi(loaded):
    """The active minimum takes a Single filer back below the screen."""
    facts, args = _request(loaded, next(r for r in ROWS if r["id"] == "3d-S-age65-X0"))
    args.update(filer_65_or_older=False, w2_income=639500)
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(
        loaded,
        replace(facts, owners=replace(facts.owners, primary_box5=639500)),
        bound.arguments,
    )
    lines = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={
            "agi": "us_1040_L11a_agi",
            "measure": "us_schedule_a_IDW4",
            "threshold": "us_schedule_a_IDW5",
            "qbi": "us_form_8995_Applied",
        },
    )
    assert lines["measure"] < lines["threshold"] < lines["agi"]
    assert lines["agi"] - lines["measure"] == pytest.approx(
        lines["qbi"], abs=ABS, rel=0
    )
    args["w2_income"] += 100
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(
            loaded,
            replace(
                facts, owners=replace(facts.owners, primary_box5=args["w2_income"])
            ),
            **args,
        )
    assert (error.value.stage, error.value.field) == ("evaluate", "us_schedule_a_Over")


@pytest.mark.parametrize(
    ("profit", "rent", "wage", "below"),
    [
        (40000, "-25674.15", "1000.05", True),
        (40000, "-25674.15", "1000.06", False),
        (40000, "-25674.15", "1000.07", False),
        (160000, "-137196.36", "999.99", True),
        (160000, "-137196.36", "1000.00", False),
        (160000, "-137196.36", "1000.01", False),
        (1500, "0", "11105.97", True),
    ],
)
def test_separate_business_schedule_r_cutoff(loaded, profit, rent, wage, below):
    """Missing-answer screen only, with fully allowed rental losses.

    All earnings fit below the wage base. Half SE = profit * .9235 * .153 / 2,
    giving 2,825.91 and 11,303.64 for the two triples around AGI 12,500.
    At 1,500 profit the deduction is 105.971625, leaving AGI 12,499.998375.
    """
    facts, args = _request(
        loaded, next(r for r in ROWS if r["id"] == "3d-M-apart-age65-X0")
    )
    facts = replace(facts, owners=replace(facts.owners, primary_box5=Decimal(wage)))
    args.update(
        w2_income=Decimal(wage),
        rental_income=Decimal(rent),
        self_employment_income=profit,
        lived_with_spouse=None,
    )
    if below:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "lived_with_spouse",
        )
    else:
        omitted = result_2026(loaded, facts, **args)
        for lived in (True, False):
            args["lived_with_spouse"] = lived
            explicit = result_2026(loaded, facts, **args)
            assert omitted.federal_total_tax == pytest.approx(
                explicit.federal_total_tax, abs=ABS, rel=0
            )
