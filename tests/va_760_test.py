"""Virginia Form 760 on the graph: age deduction, exemptions, itemizing, STA.

Expected values are independent: the blind two-model derivation archived in
docs/validation/derivations/va-760-2024-2025.md (figures used only where both
models agree) and the NJ/VA blind fixture derivation's 50/50 Spouse Tax
Adjustment illustrations (docs/validation/state-fixtures/NJ-VA-2024-2025.md,
cases 7 and 9). The credit, Schedule 1, exempt-interest and separate-return
figures come from a second blind two-model derivation (run
cold-va-va-credits-20261216T225738Z), rechecked by hand; its task and both raw
submissions are archived in docs/validation/derivations/va-760-credits-facts-2024-2025/.
Sources: Virginia Form 760 instructions, 2024 and 2025,
https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf
and .../2025-760-instructions.pdf, printed pp. 8-13 and 35.
"""

import json

import pytest

from tenforty import evaluate_return, evaluate_returns, marginal_rate
from tenforty.backends.graph import GraphBackend
from tenforty.models import FederalItemized, TaxReturnInput, UnsupportedInputError
from tenforty.state_facts import VA

pytestmark = pytest.mark.requires_graph


def _va(year, status, wages, **kwargs):
    return evaluate_return(
        year=year,
        state="VA",
        filing_status=status,
        w2_income=wages,
        backend="graph",
        **kwargs,
    )


ITEMIZED = FederalItemized(regular_tax=20_000, amt=20_000)

# (id, year, status, wages, inputs, VAGI L9, taxable L15, net tax L18)
AGREED_CASES = [
    ("S1", 2024, "Single", 55_000, {"filer_65_or_older": True}, 48_000, 37_770, 1_914),
    (
        "S2",
        2024,
        "Single",
        90_000,
        {
            "filer_65_or_older": True,
            "state_facts": VA(filer_born_on_or_before_january_1_1939=True),
        },
        78_000,
        67_770,
        3_639,
    ),
    (
        "S4",
        2025,
        "Married/Joint",
        80_000,
        {
            "filer_65_or_older": True,
            "state_facts": VA(spouse_virginia_adjusted_gross_income=30_000),
        },
        73_000,
        52_840,
        2_522,
    ),
    (
        "S5",
        2024,
        "Married/Joint",
        80_000,
        {
            "filer_65_or_older": True,
            "spouse_65_or_older": True,
            "state_facts": VA(spouse_virginia_adjusted_gross_income=20_500),
        },
        61_000,
        40_540,
        1_815,
    ),
    (
        "S7",
        2024,
        "Single",
        120_000,
        {"federal_itemized": ITEMIZED, "state_facts": VA(itemized_deductions=15_000)},
        120_000,
        104_070,
        5_727,
    ),
    (
        "S8",
        2024,
        "Single",
        120_000,
        {"federal_itemized": ITEMIZED, "state_facts": VA(itemized_deductions=7_000)},
        120_000,
        112_070,
        6_187,
    ),
    (
        "NJVA-7-5050",
        2024,
        "Married/Joint",
        100_000,
        {"state_facts": VA(spouse_virginia_adjusted_gross_income=50_000)},
        100_000,
        81_140,
        4_149,
    ),
    (
        "NJVA-9-5050",
        2025,
        "Married/Joint",
        120_000,
        {"state_facts": VA(spouse_virginia_adjusted_gross_income=60_000)},
        120_000,
        100_640,
        5_270,
    ),
]


@pytest.mark.parametrize(
    ("year", "status", "wages", "inputs", "vagi", "taxable", "tax"),
    [case[1:] for case in AGREED_CASES],
    ids=[case[0] for case in AGREED_CASES],
)
def test_independent_virginia_returns(year, status, wages, inputs, vagi, taxable, tax):
    """Lines 9, 15 and 18 match the independent derivations exactly."""
    result = _va(year, status, wages, **inputs)
    assert result.state_adjusted_gross_income == vagi
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == tax


@pytest.mark.parametrize(
    ("line", "value"),
    [("va_760_L16_va_tax", 1_379), ("va_760_L18_net_tax", 1_379)],
)
def test_s6_head_of_household_dependents(line, value):
    """S6: federal HoH files VA Filing Status 1 with three $930 Section A boxes.

    Line 15 = 40,000 - 8,750 - 2,790 = 28,460 (both models). Line 16 is
    $720 + 5.75% of the excess over $17,000 (p. 35) = 1,378.95, rounded 1,379;
    one model priced it in the 5% bracket, against the schedule. No STA, and
    line 9 is over the poverty guideline, so line 18 = state_total_tax = 1,379.
    """
    tax_input = TaxReturnInput(
        year=2025,
        state="VA",
        filing_status="Head_of_House",
        w2_income=40_000,
        num_dependents=2,
    )
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval(line) == value
    result = _va(2025, "Head_of_House", 40_000, num_dependents=2)
    assert result.state_taxable_income == 28_460
    assert result.state_total_tax == 1_379


def test_s3_computed_spouse_tax_adjustment():
    """S3: the worksheet path below the $259 shortcut, worksheet lines rounded.

    The models agree through line 16 (2,654). Every amount entered is rounded
    to whole dollars (instructions p. 8), STA worksheet line 11 copies line 16,
    and the rate schedule (p. 35) prices whole-dollar lines 8 and 9; with
    lines 8, 9 and 11 rounded (pp. 12-13) the adjustment is 197 and line 18 is
    2,654 - 197 = 2,457.
    """
    result = _va(
        2025,
        "Married/Joint",
        70_000,
        state_facts=VA(spouse_virginia_adjusted_gross_income=10_000),
    )
    assert result.state_taxable_income == 50_640
    assert result.state_total_tax == 2_457


def test_s9_odd_joint_taxable_income():
    """S9: both models agree on line 15 = 27,711 and line 18 = 1,153."""
    result = _va(
        2025,
        "Married/Joint",
        48_001,
        num_dependents=1,
        state_facts=VA(spouse_virginia_adjusted_gross_income=8_000),
    )
    assert result.state_taxable_income == 27_711
    assert result.state_total_tax == 1_153


@pytest.mark.parametrize("year", [2024, 2025])
def test_joint_return_requires_the_spouse_vagi(year):
    """The STA needs the spouse's VAGI; it has no default."""
    with pytest.raises(UnsupportedInputError, match="spouse_virginia_adjusted"):
        _va(year, "Married/Joint", 100_000)
    with pytest.raises(UnsupportedInputError, match="spouse_virginia_adjusted"):
        evaluate_return(
            year=year,
            state="VA",
            filing_status="Married/Joint",
            w2_income=100_000,
            backend="auto",
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_one_earner_zero_is_supplied_and_gives_no_adjustment(year):
    """Spouse VAGI 0 fails worksheet line 3 (0 - $930 <= 0): no STA."""
    one_earner = _va(
        year,
        "Married/Joint",
        100_000,
        state_facts=VA(spouse_virginia_adjusted_gross_income=0),
    )
    split = _va(
        year,
        "Married/Joint",
        100_000,
        state_facts=VA(spouse_virginia_adjusted_gross_income=50_000),
    )
    assert one_earner.state_total_tax - split.state_total_tax == 259


def test_spouse_vagi_must_be_whole_dollars():
    """Form 760 amounts are whole dollars."""
    with pytest.raises(ValueError):
        VA(spouse_virginia_adjusted_gross_income=10_000.5)


@pytest.mark.parametrize("year", [2024, 2025])
def test_married_separate_with_income_tested_age_box_is_refused(year):
    """The income-based age deduction tests joint AFAGI; the message says what to do."""
    for flags in ({"filer_65_or_older": True}, {"spouse_65_or_older": True}):
        with pytest.raises(UnsupportedInputError) as refusal:
            _va(year, "Married/Sep", 50_000, allow_unvalidated=True, **flags)
        message = str(refusal.value)
        assert "married filing separately" in message
        assert "born_on_or_before_january_1_1939=True" in message
        assert "Married/Joint" in message
    _va(year, "Married/Sep", 50_000)
    _va(
        year,
        "Married/Sep",
        50_000,
        spouse_65_or_older=True,
        state_facts=VA(spouse_born_on_or_before_january_1_1939=True),
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_born_before_1939_requires_the_age_box(year):
    """A 1939 birth date without the 65-or-older flag is contradictory."""
    with pytest.raises(UnsupportedInputError, match="filer_65_or_older"):
        _va(
            year,
            "Single",
            50_000,
            state_facts=VA(filer_born_on_or_before_january_1_1939=True),
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_federal_itemized_expenses_require_the_prepared_schedule_a(year):
    """Virginia Schedule A cannot be derived from the federal aggregate."""
    with pytest.raises(UnsupportedInputError, match="itemized_deductions"):
        _va(year, "Single", 120_000, federal_itemized=ITEMIZED)
    _va(
        year,
        "Single",
        120_000,
        standard_or_itemized="Standard",
        state_and_local_taxes=5_000,
    )


ZERO_ITEMIZED = "va.itemized_deductions.zero_assumed"


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("amount", [None, 0, 3_210])
def test_forced_itemized_zero_assumption(year, amount):
    """Only an omitted Virginia amount on forced Itemized adds the zero record."""
    facts = None if amount is None else VA(itemized_deductions=amount)
    inputs = dict(
        year=year,
        state="VA",
        filing_status="Married/Sep",
        w2_income=440_568,
        state_facts=facts,
    )
    elections = ["Standard", "Itemized", "Auto"]
    batch = evaluate_returns(**inputs, standard_or_itemized=elections)
    for election, row in zip(elections, batch.iter_rows(named=True), strict=True):
        result = evaluate_return(**inputs, standard_or_itemized=election)
        records = [
            record for record in result.assumptions if record.id == ZERO_ITEMIZED
        ]
        assert [json.loads(s) for s in row["assumptions"]] == [
            record.model_dump() for record in result.assumptions
        ]
        figures = result.model_dump(exclude={"assumptions"})
        assert {k: row[k] for k in figures} == figures
        if election == "Itemized" and amount is None:
            (record,) = records
            assert record.input_path == "state_facts.VA.itemized_deductions"
            assert record.value == 0
            assert "state_facts.VA(itemized_deductions=...)" in record.text
            explicit = evaluate_return(
                **(inputs | {"state_facts": VA(itemized_deductions=0)}),
                standard_or_itemized=election,
            )
            assert explicit.model_dump(exclude={"assumptions"}) == figures
        else:
            assert not records


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "expense",
    [
        {"itemized_deductions": 100},
        {"state_and_local_taxes": 100},
        {"federal_itemized": ITEMIZED},
    ],
)
def test_forced_itemized_expenses_still_require_the_fact(year, expense):
    """Each nonzero federal expense still requires the prepared Virginia amount."""
    inputs = dict(
        year=year,
        state="VA",
        w2_income=120_000,
        standard_or_itemized="Itemized",
        **expense,
    )
    for call in (evaluate_return, evaluate_returns):
        with pytest.raises(UnsupportedInputError, match="itemized_deductions"):
            call(**inputs)
    facts = VA(itemized_deductions=0)
    result = evaluate_return(**inputs, state_facts=facts)
    assert ZERO_ITEMIZED not in {record.id for record in result.assumptions}
    batch = evaluate_returns(**inputs, state_facts=facts)
    assert all(ZERO_ITEMIZED not in s for s in batch["assumptions"][0])


@pytest.mark.parametrize("year", [2024, 2025])
def test_auto_election_is_reported(year):
    """Auto applies the federal optimum to Virginia, which must follow it.

    Reported only where there is a choice: with no federal itemized expenses
    the standard deduction is the only election (tenforty-s48h.112).
    """
    itemizing = _va(
        year,
        "Single",
        50_000,
        state_and_local_taxes=5_000,
        state_facts=VA(itemized_deductions=5_000),
    )
    ids = {record.id for record in itemizing.assumptions}
    assert "va.itemized_deductions.federal_optimum" in ids
    plain = {record.id for record in _va(year, "Single", 50_000).assumptions}
    assert "va.itemized_deductions.federal_optimum" not in plain
    explicit = _va(
        year,
        "Single",
        50_000,
        standard_or_itemized="Standard",
        state_and_local_taxes=5_000,
        state_facts=VA(itemized_deductions=5_000),
    )
    assert "va.itemized_deductions.federal_optimum" not in {
        record.id for record in explicit.assumptions
    }


@pytest.mark.parametrize("year", [2024, 2025])
def test_joint_income_derivative_needs_an_owner(year):
    """The fixed spouse VAGI does not say whose income a perturbation is."""
    with pytest.raises(UnsupportedInputError):
        marginal_rate(
            year=year,
            state="VA",
            filing_status="Married/Joint",
            w2_income=100_000,
            state_facts=VA(spouse_virginia_adjusted_gross_income=50_000),
        )


def test_batch_matches_scalar_with_joint_fact():
    """Batch evaluation carries the joint fact to Married/Joint rows only."""
    frame = evaluate_returns(
        year=2024,
        state="VA",
        filing_status=["Single", "Married/Joint"],
        w2_income=[100_000],
        backend="graph",
        state_facts=VA(spouse_virginia_adjusted_gross_income=50_000),
    )
    assert list(frame["state_total_tax"]) == [
        _va(2024, "Single", 100_000).state_total_tax,
        4_149,
    ]


# --- Schedule ADJ lines 10-17 and Form 760 line 23 ---------------------------
# Blind derivation va-760-credits-facts-2024-2025/ (both models agree on every
# figure below; D1 and I2 follow the model that counted the $800 65-or-over
# exemption, p. 8, which the other omitted). state_total_tax is Form 760 line
# 18 less a nonrefundable line 23 credit. Poverty guidelines (Schedule ADJ
# line 11 table, instructions p. 24): 2024 $15,060 + $5,380 per added
# exemption; 2025 $15,650 + $5,500. Credit: $300 per exemption (line 13).

# (id, year, status, wages, dependents, line 18, state_total_tax)
GUIDELINE_CASES = [
    ("G1", 2024, "Single", 15_059, 0, 151, 0),
    ("G2", 2024, "Single", 15_060, 0, 152, 0),
    ("G3", 2024, "Single", 15_061, 0, 152, 152),
    ("G4", 2024, "Head_of_House", 20_439, 1, 374, 0),
    ("G5", 2024, "Head_of_House", 20_440, 1, 374, 0),
    ("G6", 2024, "Head_of_House", 20_441, 1, 374, 374),
    ("G7", 2024, "Married/Joint", 31_199, 2, 394, 0),
    ("G8", 2024, "Married/Joint", 31_200, 2, 394, 0),
    ("G9", 2024, "Married/Joint", 31_201, 2, 394, 394),
    ("G10", 2025, "Single", 15_649, 0, 168, 0),
    ("G11", 2025, "Single", 15_650, 0, 169, 0),
    ("G12", 2025, "Single", 15_651, 0, 169, 169),
    ("G13", 2025, "Head_of_House", 21_149, 1, 397, 0),
    ("G14", 2025, "Head_of_House", 21_150, 1, 397, 0),
    ("G15", 2025, "Head_of_House", 21_151, 1, 397, 397),
    ("G16", 2025, "Married/Joint", 32_149, 2, 416, 0),
    ("G17", 2025, "Married/Joint", 32_150, 2, 417, 0),
    ("G18", 2025, "Married/Joint", 32_151, 2, 417, 417),
    ("R1-2024", 2024, "Single", 15_000, 0, 149, 0),
    ("R1-2025", 2025, "Single", 15_000, 0, 136, 0),
]


def _credit_return(year, status, wages, dependents, **kwargs):
    facts = (
        {"state_facts": VA(spouse_virginia_adjusted_gross_income=0)}
        if status == "Married/Joint"
        else {}
    )
    return _va(
        year,
        status,
        wages,
        num_dependents=dependents,
        eitc_eligible=False,
        **facts,
        **kwargs,
    )


@pytest.mark.parametrize(
    ("year", "status", "wages", "dependents", "line_18", "total"),
    [case[1:] for case in GUIDELINE_CASES],
    ids=[case[0] for case in GUIDELINE_CASES],
)
def test_low_income_credit_at_the_guideline(
    year, status, wages, dependents, line_18, total
):
    """At or under the guideline the credit (at least $300) takes line 18 to 0."""
    result = _credit_return(year, status, wages, dependents)
    assert result.state_total_tax == total
    tax_input = TaxReturnInput(
        year=year,
        state="VA",
        filing_status=status,
        w2_income=wages,
        num_dependents=dependents,
        eitc_eligible=False,
    )
    tax_input._state_facts = (
        {"spouse_virginia_adjusted_gross_income": 0}
        if status == "Married/Joint"
        else {}
    )
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval("va_760_L18_net_tax") == line_18
    ids = {record.id for record in result.assumptions}
    assert ("va.credit.dependents_without_virginia_income" in ids) == (
        dependents > 0 and total == 0
    )


# (id, year, federal EIC, line 18, line 23, refundable chosen, state_total_tax)
EIC_CASES = [
    # E1: HoH, 2 children, $40,000. 2024: 20% of 3,316 = 663 nonrefundable
    # beats 15% = 497 refundable. 2025: no nonrefundable EIC option (line 15
    # reserved) and no low-income credit, so the 20% refundable 728 is taken.
    ("E1-2024", 2024, 40_000, 3_316, 1_393, 663, False, 730),
    ("E1-2025", 2025, 40_000, 3_640, 1_379, 728, True, 1_379),
    # E2: HoH, 2 children, $20,000. The nonrefundable option is capped at line
    # 18 (306 / 293); the refundable 15% of 6,960 = 1,044 (20% of 7,152 =
    # 1,430) is worth more, so line 18 is owed and the credit is paid.
    ("E2-2024", 2024, 20_000, 6_960, 306, 1_044, True, 306),
    ("E2-2025", 2025, 20_000, 7_152, 293, 1_430, True, 293),
]


@pytest.mark.parametrize(
    ("year", "wages", "federal_eic", "line_18", "line_23", "refundable", "total"),
    [case[1:] for case in EIC_CASES],
    ids=[case[0] for case in EIC_CASES],
)
def test_earned_income_credit_option(
    year, wages, federal_eic, line_18, line_23, refundable, total
):
    """The option worth more is taken; a refundable credit stays out of the tax.

    The federal credit is the published EIC Table row (tests/fixtures/eic_table).
    """
    result = _va(
        year,
        "Head_of_House",
        wages,
        num_dependents=2,
        eitc_eligible=True,
        num_eitc_children=2,
    )
    assert result.federal_earned_income_credit == federal_eic
    assert result.state_total_tax == total
    tax_input = TaxReturnInput(
        year=year,
        state="VA",
        filing_status="Head_of_House",
        w2_income=wages,
        num_dependents=2,
        eitc_eligible=True,
        num_eitc_children=2,
    )
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval("va_760_L18_net_tax") == line_18
    assert runtime.eval("va_760_L23_low_income_or_eic_credit") == line_23
    ids = {record.id for record in result.assumptions}
    assert ("va.credit.refundable_eic_chosen" in ids) == refundable


@pytest.mark.parametrize(("year", "total"), [(2024, 83), (2025, 76)])
def test_d1_age_benefits_bar_the_credit(year, total):
    """D1: born 1955, $26,000; the age benefits bar the credit.

    The $12,000 age deduction and the $800 exemption disqualify the credit
    though line 9 (14,000) is under the guideline.
    """
    result = _va(year, "Single", 26_000, filer_65_or_older=True, eitc_eligible=False)
    assert result.state_adjusted_gross_income == 14_000
    assert result.state_total_tax == total


@pytest.mark.parametrize(
    ("year", "taxable", "total"), [(2024, 28_770, 1_397), (2025, 28_520, 1_382)]
)
def test_i2_schedule_1_social_security_and_refund(year, taxable, total):
    """I2: wages 50,000, taxable Social Security 10,000 and a VA refund 1,000.

    Line 5 10,000, line 6 1,000; AFAGI 61,000 - 10,000 = 51,000, so the age
    deduction is 12,000 - 1,000 = 11,000; line 9 39,000.
    """
    result = _va(
        year,
        "Single",
        50_000,
        schedule_1_income=11_000,
        filer_65_or_older=True,
        state_facts=VA(taxable_other_income=0, taxable_social_security=10_000),
    )
    assert result.state_adjusted_gross_income == 39_000
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == total
    ids = {record.id for record in result.assumptions}
    assert "va.age_deduction.filer_born_after_january_1_1939" in ids
    assert "va.age_deduction.no_social_security_in_exempt_income" not in ids


@pytest.mark.parametrize(
    ("year", "taxable", "total"), [(2024, 51_570, 2_708), (2025, 51_320, 2_693)]
)
def test_i3_other_state_bond_interest_is_added(year, taxable, total):
    """I3: $1,000 of $3,000 exempt interest is Ohio bonds: Schedule ADJ line 1."""
    result = _va(
        year,
        "Single",
        60_000,
        tax_exempt_interest=3_000,
        state_facts=VA(taxable_exempt_interest=1_000),
    )
    assert result.state_adjusted_gross_income == 61_000
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == total


@pytest.mark.parametrize(
    ("year", "taxable", "total"), [(2024, 17_770, 764), (2025, 17_520, 750)]
)
def test_i4_separate_return_born_before_1939(year, taxable, total):
    """I4: Filing Status 3, born 1938: the flat $12,000 needs no spouse income."""
    result = _va(
        year,
        "Married/Sep",
        40_000,
        filer_65_or_older=True,
        state_facts=VA(filer_born_on_or_before_january_1_1939=True),
    )
    assert result.state_adjusted_gross_income == 28_000
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == total


@pytest.mark.parametrize("year", [2024, 2025])
def test_schedule_1_income_requires_the_virginia_taxable_part(year):
    """Nonzero schedule_1_income needs taxable_other_income; 0 is allowed."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _va(year, "Single", 50_000, schedule_1_income=1_000)
    assert refusal.value.identifier == "state_facts.VA.taxable_other_income"
    assert (
        refusal.value.details["criterion"] == "state.schedule_1_income.federal_amount"
    )
    exempt = _va(
        year,
        "Single",
        50_000,
        schedule_1_income=1_000,
        state_facts=VA(taxable_other_income=0),
    )
    plain = _va(year, "Single", 50_000)
    assert exempt.state_adjusted_gross_income == plain.state_adjusted_gross_income
    for bad in (
        VA(taxable_other_income=1_001),
        VA(taxable_other_income=0, taxable_social_security=1_001),
        VA(taxable_other_income=600, taxable_social_security=401),
    ):
        with pytest.raises(UnsupportedInputError):
            _va(year, "Single", 50_000, schedule_1_income=1_000, state_facts=bad)
    with pytest.raises(UnsupportedInputError):
        _va(
            year,
            "Single",
            50_000,
            schedule_1_income=-1_000,
            state_facts=VA(taxable_other_income=1),
        )
    with pytest.raises(ValueError):
        VA(taxable_other_income=-1)


@pytest.mark.parametrize("year", [2024, 2025])
def test_tax_exempt_interest_requires_the_taxable_part(year):
    """Nonzero tax_exempt_interest needs taxable_exempt_interest, at most it."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _va(year, "Single", 50_000, tax_exempt_interest=500)
    assert refusal.value.identifier == "state_facts.VA.taxable_exempt_interest"
    assert (
        refusal.value.details["criterion"] == "state.tax_exempt_interest.federal_amount"
    )
    with pytest.raises(UnsupportedInputError):
        _va(
            year,
            "Single",
            50_000,
            tax_exempt_interest=500,
            state_facts=VA(taxable_exempt_interest=501),
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_missing_social_security_split_is_reported_where_it_matters(year):
    """Absent taxable_social_security, the income test uses full federal AGI."""
    result = _va(
        year,
        "Single",
        50_000,
        schedule_1_income=11_000,
        filer_65_or_older=True,
        state_facts=VA(taxable_other_income=0),
    )
    ids = {record.id for record in result.assumptions}
    assert "va.age_deduction.no_social_security_in_exempt_income" in ids
    young = _va(
        year,
        "Single",
        50_000,
        schedule_1_income=11_000,
        state_facts=VA(taxable_other_income=0),
    )
    assert "va.age_deduction.no_social_security_in_exempt_income" not in {
        record.id for record in young.assumptions
    }


@pytest.mark.parametrize("year", [2024, 2025])
def test_birth_date_assumption_only_when_income_reduced_the_deduction(year):
    """Born after January 1, 1939 is reported only where it changed the figure."""
    reduced = _va(year, "Single", 55_000, filer_65_or_older=True)
    full = _va(year, "Single", 45_000, filer_65_or_older=True)
    stated = _va(
        year,
        "Single",
        55_000,
        filer_65_or_older=True,
        state_facts=VA(filer_born_on_or_before_january_1_1939=False),
    )
    filer_id = "va.age_deduction.filer_born_after_january_1_1939"
    assert filer_id in {record.id for record in reduced.assumptions}
    assert filer_id not in {record.id for record in full.assumptions}
    assert filer_id not in {record.id for record in stated.assumptions}


@pytest.mark.parametrize("year", [2024, 2025])
def test_separate_return_reports_the_unclaimed_credit(year):
    """Filing Status 3 gets no credit; it is reported at or under the guideline."""
    low = _va(year, "Married/Sep", 15_000)
    high = _va(year, "Married/Sep", 40_000)
    ident = "va.credit.married_separate_spouse_income"
    assert ident in {record.id for record in low.assumptions}
    assert ident not in {record.id for record in high.assumptions}
    assert low.state_total_tax > 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_undetermined_federal_eic_is_reported(year):
    """Without the EIC facts only the low-income credit is computed, and said so."""
    ident = "va.credit.federal_eic_not_determined"
    undetermined = _va(year, "Head_of_House", 40_000, num_dependents=2)
    determined = _va(
        year, "Head_of_House", 40_000, num_dependents=2, eitc_eligible=False
    )
    assert ident in {record.id for record in undetermined.assumptions}
    assert ident not in {record.id for record in determined.assumptions}
    line_18 = {2024: 1_393, 2025: 1_379}[year]  # E1 line 18, both years
    assert undetermined.state_total_tax == determined.state_total_tax == line_18


def test_batch_reports_line_assumptions_per_row():
    """Batch rows carry the same line-conditional assumptions as scalar returns."""
    frame = evaluate_returns(
        year=2024,
        state="VA",
        filing_status=["Married/Sep"],
        w2_income=[15_000, 40_000],
        backend="graph",
    )
    rows = list(frame["assumptions"])
    assert any("married_separate_spouse_income" in record for record in rows[0])
    assert not any("married_separate_spouse_income" in record for record in rows[1])


@pytest.mark.parametrize("year", [2024, 2025])
def test_us_obligation_income_is_reported_with_interest_or_dividends(year):
    """Schedule ADJ line 4 is not an input; it is reported where it could apply."""
    ident = "va.schedule_adj.line_4.no_us_obligation_income"
    for income in ({"taxable_interest": 500}, {"ordinary_dividends": 500}):
        result = _va(year, "Single", 60_000, **income)
        assert ident in {record.id for record in result.assumptions}
    assert ident not in {
        record.id for record in _va(year, "Single", 60_000).assumptions
    }


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("wages", [75_000, 81_014, 98_998])
def test_joint_age_deduction_pairs(year, wages):
    """Structural only. Two equal whole-dollar entries change together."""

    def deduction(w):
        result = _va(
            year,
            "Married/Joint",
            w,
            filer_65_or_older=True,
            spouse_65_or_older=True,
            state_facts=VA(spouse_virginia_adjusted_gross_income=20_500),
        )
        return w - result.state_adjusted_gross_income

    even, odd, next_even = (deduction(wages + i) for i in range(3))
    assert odd == even
    assert odd % 2 == 0
    assert next_even == odd - 2
