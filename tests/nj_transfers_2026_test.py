"""Independent NJ transfers. See states/nj-2026/transfers/evidence.md."""

import csv
import hashlib
from dataclasses import replace
from datetime import date
from decimal import Decimal
from fractions import Fraction

import pytest

from tests.nj_2026_test import (
    FILE,
    LINES,
    STATUS,
    DevelopmentRefusalError,
    LevelPension,
    TraditionalIRA,
    _evaluate,
    _filing_status_to_runtime,
    _year,
)

pytestmark = pytest.mark.requires_graph
ROOT = FILE.parent / "transfers"
with (ROOT / "cases.csv").open() as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row):
    """Construct the household exclusively from the stated facts."""

    def amount(name):
        return Decimal(row["in_" + name] or 0)

    status = row["status"]
    age = int(row["filer_age_12_31"])
    partner = int(row["spouse_age_12_31"] or 0)
    kids = int(row["qualifying_children_age8"])
    accounts = {}
    for side, owner in (("A", "filer"), ("B", "spouse")):
        prefix = "ira_" + owner + "_"
        if amount(prefix + "gross"):
            accounts[side] = TraditionalIRA(
                *(
                    amount(prefix + k)
                    for k in ("gross", "fed_taxable", "nj_basis_open", "value_12_31")
                )
            )
    wages = {"filer": Decimal(0), "spouse": Decimal(0)}
    box1 = extra = Decimal(0)
    for k in ("w2_1_", "w2_2_"):
        if owner := row["in_" + k + "owner"]:
            wages[owner] += amount(k + "box16")
            box1 += amount(k + "box1")
            if row["in_" + k + "deferral_type"] == "403(b)":
                extra += amount(k + "deferral")
    pension = amount("pension_gross_2026")
    plan = None
    if pension:
        assert row["in_pension_owner"] == "filer"
        assert amount("pension_monthly") * 12 == pension
        plan = LevelPension(
            date.fromisoformat(row["in_pension_start"]),
            amount("pension_monthly"),
            amount("pension_nj_contrib"),
            amount("pension_prior_nj_recovery"),
            {"N": False, "Y": True, "NA": None}[row["in_pension_employer_contributed"]],
            amount("pension_expected_return_stipulated"),
        )
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=box1,
        taxable_interest=amount("interest"),
        ira_distributions=sum(a.gross for a in accounts.values()),
        taxable_ira_distributions=sum(a.taxable for a in accounts.values()),
        pensions=pension,
        taxable_pensions=amount("pension_fed_taxable"),
        filer_65_or_older=age >= 65,
        spouse_65_or_older=partner >= 65,
        num_dependents=int(row["dependents_claimed"]),
        num_ctc_dependents=kids,
        num_eitc_children=kids,
        lived_with_spouse=True if status == "M" else None,
        eitc_eligible=status != "M"
        and bool(kids or 25 <= age < 65 or 25 <= partner < 65),
    )
    state = dict(
        Age62=age >= 62,
        Partner62=partner >= 62,
        box16=sum(wages.values()),
        OtherDependents=0,
        Students=0,
        UnderSix=0,
        deferral_403b=extra,
        ira_accounts=accounts,
        pension_plan=plan,
    )
    if status == "J" and state["Age62"] != state["Partner62"]:
        assert not amount("interest") or row["in_interest_ownership"] == "joint 50/50"
        state["owners"] = dict(
            wages_p=wages["filer"],
            wages_s=wages["spouse"],
            other_p=0,
            other_s=0,
            other_joint=amount("interest"),
            business_p=0,
            business_s=0,
            pension_p=pension,
            pension_s=0,
        )
    return federal, state


DIRECT = dict(
    fed_1a="wages_L1z_earned",
    fed_4b="wages_L4b_taxable_ira",
    fed_5b="wages_L5b_taxable_pension",
    fed_11a=LINES["fed_agi"],
    fed_27a=LINES["fed_eic"],
    nj13=LINES["l13"],
    nj15__c=LINES["l15"],
    nj16a__c=LINES["l16a"],
    nj20a__c=LINES["l20a"],
    nj20b__c="nj_1040_L20b_excluded",
    nj27__c=LINES["l27"],
    pension_wsA_l1="nj_1040_A1",
    pension_wsA_l3="nj_1040_A3",
    pension_wsB_l3_exact="nj_1040_B3",
    pension_excludable_exact="nj_1040_RecoveredNow",
    pension_taxable_exact="nj_1040_TaxablePension",
    pension_nj_basis_remaining="nj_1040_RemainingBasis",
)
for who, code in (("filer", "A"), ("spouse", "B")):
    for line in (3, 5, 6, 7, 8):
        DIRECT[f"wsC_{who}_l{line}"] = f"nj_1040_C{code}{line}"
    DIRECT[f"wsC_{who}_nj_basis_remaining"] = f"nj_1040_C{code}Remaining"
CHAIN = {
    "nj" + n: LINES["l" + n]
    for n in "28a 28b 28c 29 30 38 39 42 43 45 50 54 58 66".split()
}
CHAIN.update(
    nj67=LINES["l67_tax_due"],
    nj68=LINES["l68_overpayment"],
    nj_net_liability_after_credits=LINES["net_liability"],
    wsD_l1=LINES["wsD_1"],
    wsD_l2=LINES["wsD_2"],
    wsD_l3=LINES["wsD_3"],
    wsD_l8=LINES["wsD_8"],
    # The transfer file labels D9 before the one-spouse limitation.
    # The original graph's D9 includes the limit. Check it separately.
    wsD_l9=LINES["wsD_3"],
)
OUTPUTS = DIRECT | CHAIN | {"limited_d9": LINES["wsD_9"]}


def _variant(row):
    mixed = row["status"] == "J" and (int(row["filer_age_12_31"]) >= 62) != (
        int(row["spouse_age_12_31"]) >= 62
    )
    return "__gb_c" if mixed else "__ws_c"


@pytest.mark.parametrize(
    "row",
    ROWS,
    ids=lambda r: ("provisional-" if r["provisional_columns"] else "") + r["id"],
)
def test_transfers(row):
    """Select cents by household shape before comparing populated cells."""
    f, s = _request(row)
    if (
        row["in_pension_start"] == "2025-01-01"
        and row["in_pension_employer_contributed"] == "N"
    ):
        with pytest.raises(DevelopmentRefusalError) as error:
            _evaluate(f, s)
        assert error.value.field == "prior_nj_recovery"
        return
    suffix = _variant(row)
    if row["in_pension_employer_contributed"] == "NA" and s["pension_plan"].contributed:
        # The file leaves the employer fact unanswered where either answer
        # gives the General Rule. Exercise both explicit completions.
        _refused(f, s, "employer_contributed")
        for answer in (True, False):
            _compare(
                row,
                suffix,
                f,
                s | {"pension_plan": replace(s["pension_plan"], employer=answer)},
            )
    else:
        _compare(row, suffix, f, s)


def _refused(f, s, field):
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(f, s)
    assert error.value.field == field


def _compare(row, suffix, f, s):
    result = _evaluate(f, s, lines=OUTPUTS)
    assert result["required"] == int(row["nj_required_to_file" + suffix] == "yes")
    if row["wsD_l9" + suffix]:
        assert result["limited_d9"] == float(Fraction(row["nj28b" + suffix]))
    for name in DIRECT | CHAIN:
        cell = row[name if name in DIRECT else name + suffix]
        if cell:
            assert result[name] == float(Fraction(cell.removeprefix("PROV_"))), (
                row["id"],
                name,
                cell,
                result[name],
            )


def test_inventory():
    """The handover includes 48 cases with provisional federal cells."""
    assert (
        hashlib.sha256((ROOT / "cases.csv").read_bytes()).hexdigest()
        == "92c763e2eaab75d3a86178599c0696db34bb162ee9b93b4ad90daa8775db5c47"
    )
    assert len(ROWS) == 322
    assert sum(bool(r["provisional_columns"]) for r in ROWS) == 48


@pytest.mark.parametrize(
    "row", [r for r in ROWS if r["grid"] == "6"], ids=lambda r: r["id"]
)
def test_missing_fact(row):
    """The completed alternatives do not establish the missing household fact."""
    f, s = _request(row)
    if s["ira_accounts"]:
        account = s["ira_accounts"]["A"]
        _refused(
            f, s | {"ira_accounts": {"A": replace(account, basis=None)}}, "ira_basis"
        )
        _refused(
            f,
            s | {"ira_accounts": {"A": replace(account, year_end=None)}},
            "ira_year_end",
        )
    else:
        _refused(f, s | {"box16": None}, "box16")
        if s["deferral_403b"]:
            _refused(f, s | {"deferral_403b": 0}, "box16")


def test_pension_requires_facts():
    """Employer participation and administrator figures cannot be inferred."""
    f, s = _request(next(r for r in ROWS if r["id"] == "G4-S-C12000-EY"))
    plan = s["pension_plan"]
    for key, value, field in [
        ("employer", None, "employer_contributed"),
        ("expected", None, "expected_return"),
        ("start", date(2023, 1, 1), "pension_start"),
        ("start", None, "pension_start"),
        ("level_monthly_payment", None, "level_monthly_payment"),
        ("level_monthly_payment", Decimal(500), "level_monthly_payment"),
        ("recovered", 1, "prior_nj_recovery"),
    ]:
        _refused(f, s | {"pension_plan": replace(plan, **{key: value})}, field)
    _refused(f, s | {"pension_plan": None}, "pension_basis")


def test_published_method_examples():
    """GIT-1 & 2 p.7, E02 and E03. Prior-year method examples only."""
    graph = _year().graph
    for annual, method in [(7000, 1), (4000, 0)]:
        raw = dict(
            wages_L5b_taxable_pension=annual,
            nj_1040_Contributed=20000,
            nj_1040_Employer=1,
        )
        assert raw.keys() <= set(graph.input_names())
        runtime = graph.runtime(_filing_status_to_runtime(STATUS["S"]))
        for key in graph.input_names():
            runtime.set(key, float(raw.get(key, 0)))
        assert runtime.eval("nj_1040_ThreeYear") == method
        if method:
            assert runtime.eval("nj_1040_TaxablePension") == 0
            assert runtime.eval("nj_1040_RecoveredNow") == 7000


def test_ira_precision():
    """Bulletin p.16 E04 requires a precision choice outside the 2026 grid."""
    f, s = _request(next(r for r in ROWS if r["grid"] == "3"))
    account = TraditionalIRA(Decimal(1000), Decimal(1000), Decimal(7000), Decimal(9210))
    _refused(
        f | dict(ira_distributions=1000, taxable_ira_distributions=1000),
        s | {"ira_accounts": {"A": account}},
        "ira_basis_precision",
    )


def test_partial_pension_year():
    """Six monthly payments cannot establish a full-year Worksheet A base."""
    federal, state = _request(next(r for r in ROWS if r["id"] == "G4-S-C12000-EY"))
    july = replace(
        state["pension_plan"], start=date(2026, 7, 1), contributed=Decimal(20000)
    )
    _refused(
        federal | dict(pensions=6000, taxable_pensions=6000),
        state | {"pension_plan": july},
        "pension_start",
    )
    _refused(federal | dict(taxable_pensions=6000), state, "taxable_pensions")
