"""Independent Schedule C, SE and provisional Form 8995 checks for 2026."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _filing_status_to_runtime,
    load_development_year,
)
from tests.fixtures.business_lines_2026 import (
    business_nodes,
    cell_value,
    phase_in_nodes,
    phase_in_request,
)
from tests.fixtures.combined_replay import check_combined_replay
from tests.fixtures.development_preparation import (
    SCALAR,
    ActiveBusinessFacts,
    BatchRefusal,
    BusinessPolicy,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.gain_lines_2026 import LINES
from tests.fixtures.ordinary_lines_2026 import INVESTMENT, NODES

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/active-business-2026"
STATUS = dict(
    S="Single", J="Married/Joint", M="Married/Sep", Q="Widow(er)", H="Head_of_House"
)
# Under 100 binary64 ulps at $2^19. See evidence.md.
ABS = 1e-8


def _rows():
    with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def _id(row):
    if row["downstream_draft_dependent"].startswith("yes"):
        return "provisional-" + row["id"]
    if row["stop"]:
        return "8995A-control-" + row["id"]
    return row["id"]


@pytest.fixture(scope="module")
def loaded():
    """Share the development graph across all households."""
    return load_development_year(2026)


def _request(loaded, row):
    flags = dict.fromkeys(loaded.coverage["active_business"]["confirmations"], True)
    joint = row["status"] == "J"
    if not joint:
        flags["CoveredWagesEqualCappedBox1"] = True
    if row["status"] == "M":
        flags["SpouseNotItemizing"] = True
    primary = Decimal(row["A_W"])
    spouse = Decimal(row["B_W"]) if joint else None
    facts = ActiveBusinessFacts(flags, primary, spouse, spouse)
    args = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        eitc_eligible=False,
        w2_income=primary + (spouse or 0),
    )
    if joint:
        for who, letter in (("filer", "A"), ("spouse", "B")):
            args[who + "_self_employment_income"] = Decimal(row[letter])
            args[who + "_social_security_wages"] = Decimal(row[letter + "_cov"])
    else:
        args["self_employment_income"] = Decimal(row["A"])
    return facts, args


def _inputs(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


def _raw(loaded, prepared, nodes):

    # For a stopped 8995-A row only upstream cells have evidence.
    runtime = loaded.graph.runtime(_filing_status_to_runtime(prepared.filing_status))
    for name, value in prepared.node_inputs.items():
        runtime.set(name, value)
    return {k: runtime.eval(v) for k, v in nodes.items()}


@pytest.mark.parametrize("row", _rows(), ids=_id)
def test_active_lines(loaded, row):
    """Test actual form amounts and distinguish synthetic wages from admitted splits."""
    facts, args = _request(loaded, row)
    check_combined_replay(loaded, facts, **args)
    nodes = {k: v for k, v in business_nodes().items() if row.get(k)}
    if row["stop"]:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_form_8995_Over",
        )
        actual = _raw(loaded, _inputs(loaded, facts, args), nodes)
    else:
        over = next(
            (
                k
                for k in ("A", "B")
                if row[k + "_cov"] and Decimal(row[k + "_cov"]) > Decimal(row[k + "_W"])
            ),
            None,
        )
        if over:
            field = ("filer" if over == "A" else "spouse") + "_social_security_wages"
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, facts, **args)
            assert error.value.field == field
            prepared = _inputs(loaded, facts, args | {field: 0})
            key = "us_schedule_se_L8a" if over == "A" else "us_schedule_se_b_L8a"
            prepared = replace(
                prepared,
                node_inputs=prepared.node_inputs
                | {loaded.coverage["input_nodes"][key]: float(args[field])},
            )
        else:
            prepared = _inputs(loaded, facts, args)
            result = result_2026(loaded, facts, **args)
            for field, cell in (
                ("federal_qbi_deduction", "F1040_13b"),
                ("federal_se_tax", "S2_4"),
                ("federal_total_tax", "F1040_24a"),
            ):
                if not row[cell]:
                    assert cell == "S2_4" and not row["SEA_6"] and not row["SEB_6"]
                    continue
                assert getattr(result, field) == pytest.approx(
                    float(row[cell]), abs=ABS, rel=0
                )
        actual = _evaluate_prepared(loaded, prepared, additional_outputs=nodes)
    for k in nodes:
        assert actual[k] == pytest.approx(float(row[k]), abs=ABS, rel=0), k


def test_joint_zip_and_consent(loaded):
    """Exercise omission, explicit zero, joint aggregation and draft consent."""
    rows = [r for r in _rows() if r["id"].startswith("g5-J-B0-")]
    assert len(rows) == 9
    inputs = [_request(loaded, row) for row in rows]
    facts, args = inputs[0]
    frame = evaluate_returns_2026(
        loaded,
        facts,
        mode="zip",
        **{
            k: [float(a[k]) if isinstance(a[k], Decimal) else a[k] for _, a in inputs]
            for k in args
        },
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [float(r["F1040_24a"]) for r in rows], abs=ABS, rel=0
    )
    for k in (
        "spouse_self_employment_income",
        "filer_self_employment_income",
        "filer_social_security_wages",
        "spouse_social_security_wages",
    ):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {k: None}))
        assert error.value.field == k
    for flag in facts.confirmations:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(
                loaded,
                replace(facts, confirmations=dict(facts.confirmations) | {flag: False}),
                **args,
            )
        assert error.value.field == "confirmations." + flag
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **args, self_employment_income=1)
    assert error.value.field == "self_employment_income"


def test_nonjoint_covered_wages_need_confirmation(loaded):
    """Require permission to infer covered wages from box 1."""
    rows = _rows()
    assert len(rows) == 68
    facts, args = _request(loaded, next(r for r in rows if r["status"] == "S"))
    flags = dict(facts.confirmations)
    del flags["CoveredWagesEqualCappedBox1"]
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, replace(facts, confirmations=flags), **args)
    assert error.value.field == "confirmations.CoveredWagesEqualCappedBox1"


def _business_rows(group, count):
    with (ROOT / group / "cases.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == count
    return rows


def _owner_columns(row):
    # Use the minimum set's spelling for common inputs and line numbers.
    aliases = {
        "f_material_participation": "F_material_participation",
        "s_material_participation": "B_material_participation",
        "PROV_f8995_l1i_c": "PROV_8995_1i",
        "PROV_f8995_l1ii_c": "PROV_8995_1ii",
    }
    for owner, who in (("f", "filer"), ("s", "spouse")):
        for box in (1, 3, 5, 7):
            aliases[f"{owner}_box{box}"] = f"{who}_w2_box{box}"
    cells = {}
    for key, value in row.items():
        prefix, marker, line = key.partition("_l")
        if marker and line[:1].isdigit():
            name = ("PROV_8995" if prefix == "PROV_f8995" else prefix) + "_" + line
        else:
            name = key
        name = aliases.get(key, name)
        assert name not in cells
        cells[name] = value
    return cells


MINIMUM = _business_rows("minimum", 96)
OWNERS = [_owner_columns(r) for r in _business_rows("owners", 68)]


def _business_request(loaded, row):
    joint = row["status"] == "J"
    flags = dict.fromkeys(loaded.coverage["active_business"]["confirmations"], True)
    flags["ActiveNonfarmNonSSTB"] = row["F_material_participation"] == "Y" and (
        not row["B"] or row["B_material_participation"] == "Y"
    )
    if not joint:
        flags["CoveredWagesEqualCappedBox1"] = True
    if row["status"] == "M":
        flags["SpouseNotItemizing"] = True
    facts = ActiveBusinessFacts(
        flags,
        Decimal(row["filer_w2_box5"]),
        Decimal(row["spouse_w2_box1"]) if joint else None,
        Decimal(row["spouse_w2_box5"]) if joint else None,
    )
    args = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        eitc_eligible=False,
        w2_income=Decimal(row["W"]),
    )
    if joint:
        # A missing second business contributes zero on the split input route.
        args.update(
            filer_self_employment_income=Decimal(row["F"]),
            spouse_self_employment_income=Decimal(row["B"] or "0"),
            filer_social_security_wages=Decimal(row["filer_w2_box3"])
            + Decimal(row["filer_w2_box7"]),
            spouse_social_security_wages=Decimal(row["spouse_w2_box3"])
            + Decimal(row["spouse_w2_box7"]),
        )
    else:
        args["self_employment_income"] = Decimal(row["F"])
    return facts, args


def _cell(row, name):
    if name in row:
        return name
    return "PROV_" + (name[1:] if name.startswith("f6251_") else name)


def _business_nodes(row):
    names = NODES | INVESTMENT | {"f1040_24a": "us_1040_L24a_total_tax"}
    for key, node in business_nodes().items():
        if key.startswith("PROV_8995_"):
            names[key.removeprefix("PROV_")] = node
        elif key.startswith(("SEA_", "SEB_")):
            names[key.replace("SEA_", "se_f_").replace("SEB_", "se_s_")] = node
    names.update(
        # With no rent, line 4a is Schedule 1 line 3. Only the net
        # after excluding active income on 4b reaches 4c and line 8.
        f8960_4a=names["s1_3"],
        qbi_f_after=names["8995_1i"],
        qbi_s_after=names["8995_1ii"],
        qbi_active_total=names["8995_2"],
        qbi_combined_total=names["8995_2"],
        STAT_qbi_deduction=names["8995_17"],
        STAT_taxable_income=names["f1040_15"],
    )
    nodes = {}
    for key, value in row.items():
        name = key.removeprefix("PROV_")
        if name.startswith("6251_"):
            name = "f" + name
        if value and name in names:
            nodes[key] = names[name]
    return nodes


@pytest.mark.parametrize(
    "row",
    MINIMUM + OWNERS,
    ids=lambda r: (
        "provisional-" + ("control-" if r.get("control") == "Y" else "") + r["case_id"]
    ),
)
def test_business_limits(loaded, row):
    """Check owner-level SE, Medicare, QBI aggregation and the return-level minimum."""
    facts, args = _business_request(loaded, row)
    check_combined_replay(loaded, facts, **args)
    if row["case_id"] == "3n-S-W60000-F1500-NP":
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "admit",
            "confirmations.ActiveNonfarmNonSSTB",
        )
        return
    nodes = _business_nodes(row)
    if "control" in row:
        assert {
            "qbi_f_after",
            "f8959_13",
            "f8959_18",
            "s2_11",
            "s2_17b",
        } <= nodes.keys()
        if row["B"]:
            assert "qbi_s_after" in nodes
    assert {
        "PROV_8995_16",
        "PROV_8995_17",
        _cell(row, "f1040_13b"),
        _cell(row, "f1040_15"),
        _cell(row, "f6251_1b"),
        _cell(row, "f1040_24a"),
    } <= nodes.keys()
    actual = _evaluate_prepared(
        loaded, _inputs(loaded, facts, args), additional_outputs=nodes
    )
    for key in nodes:
        assert actual[key] == pytest.approx(float(row[key]), rel=0, abs=ABS), key
    result = result_2026(loaded, facts, **args)
    assert result.federal_qbi_deduction == pytest.approx(
        float(row[_cell(row, "f1040_13b")]), rel=0, abs=ABS
    )
    assert result.federal_total_tax == pytest.approx(
        float(row[_cell(row, "f1040_24a")]), rel=0, abs=ABS
    )


def test_business_limits_zip(loaded):
    """Keep losses and the downward tax steps in the same batch as zero wages."""
    rows = [r for r in MINIMUM + OWNERS if r["F_material_participation"] == "Y"]
    assert len(rows) == 163
    requests = [_business_request(loaded, row) for row in rows]
    columns = {key for _, args in requests for key in args}
    frame = evaluate_returns_2026(
        loaded,
        [facts for facts, _ in requests],
        mode="zip",
        **{
            key: [args.get(key, SCALAR.parameters[key].default) for _, args in requests]
            for key in columns
        },
    )
    for field, cell in (
        ("federal_total_tax", "f1040_24a"),
        ("federal_qbi_deduction", "f1040_13b"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [float(row[_cell(row, cell)]) for row in rows], rel=0, abs=ABS
        )


@pytest.mark.parametrize(
    ("field", "amount"),
    [
        ("w2_income", 300_000.01),
        ("box5", 150_000.01),
        ("filer_social_security_wages", 150_000.01),
        ("spouse_social_security_wages", 150_000.01),
        ("spouse_self_employment_income", -100_000.01),
    ],
)
def test_business_owner_bounds(loaded, field, amount):
    """Reject a cent outside household or individual owner limits by name."""
    facts, args = _business_request(
        loaded, next(r for r in OWNERS if r["case_id"] == "OWN-D-300")
    )
    if field == "box5":
        facts = replace(facts, spouse_box5=amount)
    else:
        args[field] = amount
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **args)
    assert (error.value.stage, error.value.field) == ("prepare", field)


HIGH = _business_rows("high", 150)


@pytest.mark.parametrize(
    "row",
    HIGH,
    ids=lambda r: (
        ("routing-control-" if r["routing_control"] == "1" else "provisional-")
        + r["id"]
    ),
)
def test_high_business(loaded, row):
    """Compare exact-fraction QBI phase-ins and all reached transfers."""
    facts, args = phase_in_request(loaded, row)
    nodes = phase_in_nodes(row)
    prepared = _inputs(loaded, facts, args)
    if row["routing_control"] == "1":
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_form_8995_Over",
        )
        actual = _raw(loaded, prepared, nodes)
    else:
        assert {
            "PROV_f1040_13b",
            "PROV_f1040_15",
            "PROV_f1040_16",
            "PROV_f6251_11",
            "PROV_f1040_24a",
        } <= nodes.keys()
        result = result_2026(loaded, facts, **args)
        assert result.federal_total_tax == pytest.approx(
            cell_value(row["PROV_f1040_24a"]), abs=ABS, rel=0
        )
        actual = _evaluate_prepared(loaded, prepared, additional_outputs=nodes)
    for k in nodes:
        assert actual[k] == pytest.approx(cell_value(row[k]), abs=ABS, rel=0), k
    assert (actual["stat_ti_before_qbi"] > cell_value(row["thr_199a"])) == row[
        "PROV_required_form"
    ].startswith("8995-A")


def test_phase_in_zip(loaded):
    """Compare both QBI forms and their total taxes in one batch."""
    rows = [r for r in HIGH if r["routing_control"] == "0"]
    assert len(rows) == 146
    requests = [phase_in_request(loaded, row) for row in rows]
    frame = evaluate_returns_2026(
        loaded,
        [facts for facts, _ in requests],
        mode="zip",
        **{
            key: [args.get(key, SCALAR.parameters[key].default) for _, args in requests]
            for key in {key for _, args in requests for key in args}
        },
    )
    for field, cell in (
        ("federal_total_tax", "PROV_f1040_24a"),
        ("federal_qbi_deduction", "PROV_f1040_13b"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [cell_value(row[cell]) for row in rows], rel=0, abs=ABS
        )


def test_phase_in_scope(loaded):
    """Require explicit business scope and valid owner wage facts."""
    facts, args = phase_in_request(
        loaded, next(r for r in HIGH if r["status"] == "S" and Decimal(r["W"]) > 0)
    )
    flags = facts.business.confirmations
    for key in flags:
        policy = BusinessPolicy(flags | {key: False}, False)
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, replace(facts, business=policy), **args)
        assert error.value.field == f"confirmations.{key}"
    for key in ("qbi_w2_wages", "qbi_ubia", "qbi_is_sstb"):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {key: 1}))
        assert error.value.field == key
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, replace(facts, owners=WageOwners(0)), **args)
    assert error.value.field == "primary_box5"


def test_second_business_at_threshold(loaded):
    """A zero profit is still a business. Joint threshold plus standard, less $100 of profit below the SE stop."""
    facts, args = phase_in_request(
        loaded, next(r for r in HIGH if r["routing_control"] == "1")
    )
    wages = Decimal("403500") + 32200 - 100
    args.update(
        filer_self_employment_income=100,
        spouse_self_employment_income=0,
        filer_social_security_wages=184500,
        spouse_social_security_wages=0,
    )
    for step in (Decimal(0), Decimal("0.01")):
        facts = replace(facts, owners=WageOwners(wages + step, 0, 0))
        args["w2_income"] = wages + step
        if not step:
            result_2026(loaded, facts, **args)
        else:
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, facts, **args)
            assert error.value.field == "us_form_8995_Over"


@pytest.mark.parametrize("qualified", ["5000", "123.45", "0.01", "777.77"])
def test_business_gains_tax_table_edges(loaded, qualified):
    """The independent review family lands on 256 exact Tax Table row starts."""
    for n in range(338, 594):
        wages = Decimal("62.50") * n - Decimal("21074.09")
        row = dict(
            status="S",
            W=wages,
            filer_box5=wages,
            F="40000",
            B="",
            mode="Standard",
            F_class="nonSSTB",
            O=qualified,
            QD=qualified,
            ST="0",
            LT="0",
            X="0",
            I="0",
            T="0",
        )
        base = 50 * n
        midpoint_tax = 1240 + (base + 25 - 12400) * 12 // 100
        # Moving $50 of wages into $40 of collectibles preserves D14:
        # QBI's income limit falls by $10 and D13 still excludes collectibles.
        for special in (False, True):
            if special:
                row.update(W=wages - 50, filer_box5=wages - 50, LT="40")
            facts, args = phase_in_request(loaded, row)
            if special:
                args["collectibles_gain"] = 40
            line = "sdtw_14" if special else "qdcgtw_5"
            table = "sdtw_44" if special else "qdcgtw_22"
            actual = _evaluate_prepared(
                loaded,
                _inputs(loaded, facts, args),
                additional_outputs={
                    key: LINES[key] for key in (line, table, "f1040_16", "f1040_24a")
                },
            )
            assert actual[line] == pytest.approx(base, abs=ABS, rel=0), (n, line)
            assert actual[table] == midpoint_tax, (n, table)
            assert actual["f1040_16"] == pytest.approx(midpoint_tax, abs=ABS, rel=0), (
                n,
                line,
            )
            assert actual["f1040_24a"] == pytest.approx(
                midpoint_tax + 5651.82, abs=ABS, rel=0
            ), (n, line)


def _sole_business(loaded, status, wages, profit):
    return phase_in_request(
        loaded,
        dict(
            status=status,
            W=wages,
            filer_box5=wages,
            F=profit,
            B="",
            spouse_box1="0",
            spouse_box5="0",
            spouse_box3="0",
            filer_covered_wages=min(Decimal(wages), 184500),
            mode="Standard",
            F_class="nonSSTB",
            O="0",
            QD="0",
            ST="0",
            LT="0",
            X="0",
            I="0",
            T="0",
        ),
    )


@pytest.mark.parametrize(
    "wages,profit,taxable,tax",
    [
        ("43223.17", "45565.11", "59999.999999998", 7907),
        ("39925.91", "50000", "60000", 7918),
        ("36628.65", "54434.89", "60000.000000002", 7918),
    ],
)
@pytest.mark.parametrize("transport", [Decimal, float])
def test_business_subcent_table_boundary(
    loaded, wages, profit, taxable, tax, transport
):
    """AGY witness and reflections. Pub 1040 (2026) Tax Table, Single, pp. 9-10."""
    facts, args = _sole_business(loaded, "S", wages, profit)
    args.update(
        w2_income=transport(wages),
        self_employment_income=transport(profit),
        vehicle_loan_interest=1000,
    )
    actual = _evaluate_prepared(
        loaded,
        _inputs(loaded, facts, args),
        additional_outputs={
            "ti": "us_1040_L15_taxable_income",
            "tax": "us_1040_L16_ordinary_tax",
        },
    )
    assert actual["ti"] == float(taxable)
    assert actual["tax"] == tax


@pytest.mark.parametrize(
    "status,threshold,deduction",
    [
        ("S", 201750, 16100),
        ("H", 201750, 24150),
        ("Q", 201750, 32200),
        ("M", 201775, 16100),
        ("J", 403500, 32200),
    ],
)
def test_business_type_at_threshold(loaded, status, threshold, deduction):
    """$100 profit is below the Schedule SE stop. Route on AGI less the standard deduction."""
    wages = Decimal(threshold + deduction - 100)
    low, tie, high = [
        _sole_business(loaded, status, wages + step, 100)
        for step in (Decimal("-0.01"), 0, Decimal("0.01"))
    ]
    for facts, args in (low, tie, high):
        explicit = result_2026(loaded, facts, **args)
        args.pop("qbi_is_sstb")
        if facts == high[0]:
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, facts, **args)
            assert (error.value.stage, error.value.field) == ("evaluate", "qbi_is_sstb")
            result_2026(loaded, facts, **args, qbi_is_sstb=True)
        else:
            assert result_2026(loaded, facts, **args) == explicit
    with pytest.raises(BatchRefusal) as batch:
        evaluate_returns_2026(
            loaded,
            [low[0], tie[0], high[0]],
            mode="zip",
            **(tie[1] | {"w2_income": [a["w2_income"] for _, a in (low, tie, high)]}),
        )
    assert (batch.value.row_index, batch.value.field) == (2, "qbi_is_sstb")
