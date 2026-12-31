"""Regression tests: OTS baseline scenarios and sanity checks.

These tests capture current OTS library behavior to detect unexpected changes.
The expected values have NO external validation - they only detect regressions,
not correctness.

Also includes range-based sanity checks and monotonicity tests.
"""

import pytest

from tenforty.state_facts import IA, IN, MS, OH, VA
from tests.fixtures.ots_reference import evaluate_return

from .fixtures.required_facts import credit_neutral_facts
from .fixtures.scenarios import (
    REGRESSION_SCENARIOS,
    TaxScenario,
    run_tax_scenario,
    scenario_params,
)

# Range-based sanity check scenarios (not exact values, just reasonable ranges)
AL_SCENARIOS = [
    {
        "year": 2024,
        "state": "AL",
        "filing_status": "Single",
        "w2_income": 25000,
        "state_adjustment": 3000.0,  # Standard deduction from AL chart
        "expected_federal_min": 900,
        "expected_federal_max": 1200,
        "expected_state_min": 950,
        "expected_state_max": 1150,
    },
    {
        "year": 2024,
        "state": "AL",
        "filing_status": "Single",
        "w2_income": 50000,
        "state_adjustment": 2500.0,  # Standard deduction minimum (high AGI)
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 2200,
        "expected_state_max": 2450,
    },
    {
        "year": 2024,
        "state": "AL",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "state_adjustment": 5000.0,  # Standard deduction minimum (high AGI)
        "expected_federal_min": 7800,
        "expected_federal_max": 8200,
        "expected_state_min": 4550,
        "expected_state_max": 4800,
    },
    {
        "year": 2025,
        "state": "AL",
        "filing_status": "Single",
        "w2_income": 50000,
        "state_adjustment": 2500.0,  # Standard deduction minimum (high AGI)
        "expected_federal_min": 3650,
        "expected_federal_max": 4050,
        "expected_state_min": 2000,
        "expected_state_max": 2450,
    },
]

NY_SCENARIOS = [
    {
        "year": 2024,
        "state": "NY",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 3500,
        "expected_state_max": 4500,
    },
    {
        "year": 2024,
        "state": "NY",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 8000,
        "expected_state_max": 9000,
    },
    {
        "year": 2024,
        "state": "NY",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 10000,
        "expected_state_max": 12000,
    },
    {
        "year": 2023,
        "state": "NY",
        "filing_status": "Single",
        "w2_income": 100000,
        "expected_federal_min": 13000,
        "expected_federal_max": 17000,
        "expected_state_min": 4500,
        "expected_state_max": 5500,
    },
]

# AZ scenarios use graph backend (flat 2.5% rate for 2024 and 2025).
AZ_SCENARIOS = [
    {
        "year": 2024,
        "state": "AZ",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 1400,
        "expected_state_max": 1600,
    },
    {
        "year": 2024,
        "state": "AZ",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 3200,
        "expected_state_max": 3500,
    },
    {
        "year": 2024,
        "state": "AZ",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 4100,
        "expected_state_max": 4400,
    },
    # 2025: Rate unchanged at 2.5%, but standard deduction increased (conforms to federal)
    {
        "year": 2025,
        "state": "AZ",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 7600,
        "expected_federal_max": 9800,
        "expected_state_min": 1150,
        "expected_state_max": 1550,
    },
]

# GA scenarios use graph backend (flat 5.39% rate for 2024).
GA_SCENARIOS = [
    {
        "year": 2024,
        "state": "GA",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3950,
        "expected_federal_max": 4200,
        "expected_state_min": 1900,
        "expected_state_max": 2200,
    },
    {
        "year": 2024,
        "state": "GA",
        "filing_status": "Single",
        "w2_income": 100000,
        "expected_federal_min": 13500,
        "expected_federal_max": 14200,
        "expected_state_min": 4700,
        "expected_state_max": 5400,
    },
    {
        "year": 2024,
        "state": "GA",
        "filing_status": "Married/Joint",
        "w2_income": 150000,
        "expected_federal_min": 16500,
        "expected_federal_max": 17000,
        "expected_state_min": 6700,
        "expected_state_max": 7300,
    },
]

MD_SCENARIOS = [
    {
        "year": 2024,
        "state": "MD",
        "filing_status": "Single",
        "w2_income": 50000,
        "dependent_exemptions": 3200,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 1900,
        "expected_state_max": 2200,
    },
    {
        "year": 2024,
        "state": "MD",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "dependent_exemptions": 6400,
        "expected_federal_min": 7800,
        "expected_federal_max": 8200,
        # No state range: the legacy 4,200-4,700 band was fitted to the graph's
        # former Single 2024 standard deduction (tenforty-b72.45, fixed), not
        # the $5,450 joint one. Blind MD values:
        # docs/validation/state-fixtures/MD-2024-2025.md.
    },
    {
        "year": 2025,
        "state": "MD",
        "filing_status": "Single",
        "w2_income": 50000,
        "dependent_exemptions": 3200,
        "expected_federal_min": 3650,
        "expected_federal_max": 4050,
        "expected_state_min": 1700,
        "expected_state_max": 2200,
    },
]

MO_SCENARIOS = [
    {
        "year": 2024,
        "state": "MO",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 1400,
        "expected_state_max": 1600,
    },
    {
        "year": 2024,
        "state": "MO",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8200,
        "expected_state_min": 3100,
        "expected_state_max": 3400,
    },
    {
        "year": 2025,
        "state": "MO",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3650,
        "expected_federal_max": 4050,
        "expected_state_min": 1150,
        "expected_state_max": 1550,
    },
]

MT_SCENARIOS = [
    {
        "year": 2024,
        "state": "MT",
        "filing_status": "Single",
        "w2_income": 30000,
        "expected_federal_min": 1550,
        "expected_federal_max": 1700,
        "expected_state_min": 700,
        "expected_state_max": 750,
    },
    {
        "year": 2024,
        "state": "MT",
        "filing_status": "Married/Joint",
        "w2_income": 60000,
        "expected_federal_min": 3150,
        "expected_federal_max": 3350,
        "expected_state_min": 1400,
        "expected_state_max": 1500,
    },
    {
        "year": 2025,
        "state": "MT",
        "filing_status": "Single",
        "w2_income": 35000,
        "expected_federal_min": 1900,
        "expected_federal_max": 2250,
        "expected_state_min": 700,
        "expected_state_max": 1000,
    },
]

RI_SCENARIOS = [
    {
        "year": 2024,
        "state": "RI",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2750,
        "expected_federal_max": 2900,
        "expected_state_min": 1080,
        "expected_state_max": 1130,
    },
    {
        "year": 2024,
        "state": "RI",
        "filing_status": "Married/Joint",
        "w2_income": 80000,
        "expected_federal_min": 5550,
        "expected_federal_max": 5750,
        "expected_state_min": 2180,
        "expected_state_max": 2250,
    },
    {
        "year": 2025,
        "state": "RI",
        "filing_status": "Single",
        "w2_income": 45000,
        "expected_federal_min": 3100,
        "expected_federal_max": 3450,
        "expected_state_min": 1050,
        "expected_state_max": 1310,
    },
]

DC_SCENARIOS = [
    {
        "year": 2024,
        "state": "DC",
        "filing_status": "Single",
        "w2_income": 45000,
        "expected_federal_min": 3350,
        "expected_federal_max": 3500,
        "expected_state_min": 1580,
        "expected_state_max": 1670,
    },
    {
        "year": 2024,
        "state": "DC",
        "filing_status": "Married/Joint",
        "w2_income": 90000,
        "expected_federal_min": 6750,
        "expected_federal_max": 6900,
        "expected_state_min": 3500,
        "expected_state_max": 3650,
    },
    {
        "year": 2025,
        "state": "DC",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3700,
        "expected_federal_max": 4050,
        "expected_state_min": 1650,
        "expected_state_max": 1950,
    },
]

ND_SCENARIOS = [
    {
        "year": 2024,
        "state": "ND",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2750,
        "expected_federal_max": 2900,
        "expected_state_min": 0,
        "expected_state_max": 10,
    },
    {
        "year": 2024,
        "state": "ND",
        "filing_status": "Single",
        "w2_income": 70000,
        "expected_federal_min": 7150,
        "expected_federal_max": 7350,
        "expected_state_min": 150,
        "expected_state_max": 175,
    },
    {
        "year": 2025,
        "state": "ND",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8250,
        "expected_state_min": 15,
        "expected_state_max": 235,
    },
]

NH_SCENARIOS = [
    # NH taxes interest and dividends only (not W2 income)
    {
        "year": 2024,
        "state": "NH",
        "filing_status": "Single",
        "w2_income": 50000,
        "taxable_interest": 10000,
        "expected_federal_min": 5100,
        "expected_federal_max": 5300,
        "expected_state_min": 200,
        "expected_state_max": 250,
    },
    {
        "year": 2024,
        "state": "NH",
        "filing_status": "Married/Joint",
        "w2_income": 80000,
        "taxable_interest": 20000,
        "ordinary_dividends": 5000,
        "expected_federal_min": 8500,
        "expected_federal_max": 8750,
        "expected_state_min": 580,
        "expected_state_max": 630,
    },
    {
        "year": 2025,
        "state": "NH",
        "filing_status": "Single",
        "w2_income": 50000,
        "taxable_interest": 10000,
        "expected_federal_min": 4850,
        "expected_federal_max": 5250,
        "expected_state_min": 0,
        "expected_state_max": 0,
    },
]

MN_SCENARIOS = [
    {
        "year": 2024,
        "state": "MN",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 1850,
        "expected_state_max": 2050,
    },
    {
        "year": 2024,
        "state": "MN",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8200,
        "expected_state_min": 4000,
        "expected_state_max": 4300,
    },
    {
        "year": 2025,
        "state": "MN",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3650,
        "expected_federal_max": 4050,
        "expected_state_min": 1600,
        "expected_state_max": 2000,
    },
]

# PA scenarios use graph backend since OTS PA_40 crashes.
PA_SCENARIOS = [
    {
        "year": 2024,
        "state": "PA",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 2000,
        "expected_state_max": 2700,
    },
    {
        "year": 2024,
        "state": "PA",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 4000,
        "expected_state_max": 5200,
    },
    {
        "year": 2024,
        "state": "PA",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 5500,
        "expected_state_max": 6800,
    },
]

SC_SCENARIOS = [
    {
        "year": 2024,
        "state": "SC",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 1400,
        "expected_state_max": 1600,
    },
    {
        "year": 2024,
        "state": "SC",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8200,
        "expected_state_min": 3600,
        "expected_state_max": 3900,
    },
    {
        "year": 2025,
        "state": "SC",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3750,
        "expected_federal_max": 4000,
        "expected_state_min": 1150,
        "expected_state_max": 1550,
    },
]

MI_SCENARIOS = [
    {
        "year": 2024,
        "state": "MI",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 2900,
        "expected_state_max": 3400,
    },
    {
        "year": 2024,
        "state": "MI",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 6000,
        "expected_state_max": 6700,
    },
    {
        "year": 2024,
        "state": "MI",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 8000,
        "expected_state_max": 9000,
    },
]

NJ_SCENARIOS = [
    {
        "year": 2024,
        "state": "NJ",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 9000,
        "expected_state_min": 2500,
        "expected_state_max": 2800,
    },
    {
        "year": 2024,
        "state": "NJ",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 7200,
        "expected_state_max": 7600,
    },
    {
        "year": 2024,
        "state": "NJ",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 8500,
        "expected_state_max": 9000,
    },
]

NC_SCENARIOS = [
    {
        "year": 2024,
        "state": "NC",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 2500,
        "expected_state_max": 3100,
    },
    {
        "year": 2024,
        "state": "NC",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 5800,
        "expected_state_max": 6500,
    },
    {
        "year": 2024,
        "state": "NC",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 7500,
        "expected_state_max": 8200,
    },
]

OH_SCENARIOS = [
    {
        "year": 2024,
        "state": "OH",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 1625,
        "expected_state_max": 1675,
    },
    {
        "year": 2024,
        "state": "OH",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 4000,
        "expected_state_max": 4100,
    },
    {
        "year": 2024,
        "state": "OH",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        # Unverified legacy range, set with no joint filing credit: the
        # spouses-do-not-both-qualify case, now stated (tenforty-b72.53).
        "state_facts": OH(spouses_both_have_qualifying_income=False),
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 5711,
        "expected_state_max": 5811,
    },
]

WI_SCENARIOS = [
    {
        "year": 2024,
        "state": "WI",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 3200,
        "expected_state_max": 4000,
    },
    {
        "year": 2024,
        "state": "WI",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 7000,
        "expected_state_max": 8000,
    },
    {
        "year": 2024,
        "state": "WI",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 9500,
        "expected_state_max": 10800,
    },
]

VT_SCENARIOS = [
    # Federal windows: unverified legacy, unchanged. The legacy state windows
    # omitted the IN-111 Line 5e exemption and were retired in b72.19. A state
    # window is kept only where the blind derivation in
    # docs/validation/state-fixtures/VT-2024-2025.md covers the same return.
    {
        "year": 2024,
        "state": "VT",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 8500,
    },
    {
        "year": 2024,
        "state": "VT",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 25000,
        "expected_federal_max": 26000,
        # Blind derivation scenario 7: TI 137,500, Schedule X -> $7,733. The
        # graph is unrounded; +/- $1 for published-base and whole-dollar
        # rounding (tenforty-b72.42).
        "expected_state_min": 7733 - 1.0,
        "expected_state_max": 7733 + 1.0,
    },
    {
        "year": 2024,
        "state": "VT",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 28000,
    },
]

MA_SCENARIOS = [
    {
        "year": 2024,
        "state": "MA",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 3000,
        "expected_state_max": 4000,
    },
    {
        "year": 2024,
        "state": "MA",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 6500,
        "expected_state_max": 8500,
    },
    {
        "year": 2024,
        "state": "MA",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 9000,
        "expected_state_max": 11000,
    },
    {
        "year": 2025,
        "state": "MA",
        "filing_status": "Single",
        "w2_income": 100000,
        "expected_federal_min": 13300,
        "expected_federal_max": 14500,
        "expected_state_min": 4300,
        "expected_state_max": 5000,
    },
]

IL_SCENARIOS = [
    {
        "year": 2024,
        "state": "IL",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 3500,
        "expected_state_max": 3900,
    },
    {
        "year": 2024,
        "state": "IL",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 7000,
        "expected_state_max": 7700,
    },
    {
        "year": 2024,
        "state": "IL",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 9500,
        "expected_state_max": 10300,
    },
]

IN_SCENARIOS = [
    {
        "year": 2024,
        "state": "IN",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 2100,
        "expected_state_max": 2400,
    },
    {
        "year": 2024,
        "state": "IN",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 4300,
        "expected_state_max": 4800,
    },
    {
        "year": 2024,
        "state": "IN",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 5800,
        "expected_state_max": 6300,
    },
    # 2025: Rate decreased from 3.05% to 3.00%
    {
        "year": 2025,
        "state": "IN",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 7600,
        "expected_federal_max": 9800,
        "expected_state_min": 1850,
        "expected_state_max": 2350,
    },
]

VA_SCENARIOS = [
    {
        "year": 2024,
        "state": "VA",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 3500,
        "expected_state_max": 3600,
    },
    {
        "year": 2024,
        "state": "VA",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 7000,
        "expected_state_max": 8500,
    },
    {
        "year": 2024,
        "state": "VA",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "state_facts": VA(spouse_virginia_adjusted_gross_income=0),
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 9500,
        "expected_state_max": 11000,
    },
]


@pytest.mark.parametrize("scenario", scenario_params(REGRESSION_SCENARIOS))
def test_ots_baseline(scenario: TaxScenario):
    """Test against captured OTS baseline values (regression detection only).

    These expected values are OTS output captured at a point in time.
    They detect library behavior changes but do NOT validate correctness.
    """
    run_tax_scenario(scenario)


def _run_range_scenario(scenario):
    """Run a range-based sanity check scenario."""
    kwargs = dict(
        year=scenario["year"],
        state=scenario["state"],
        filing_status=scenario["filing_status"],
        w2_income=scenario["w2_income"],
        # Missouri graph returns need the EIC facts; the ranges assume none.
        eitc_eligible=False,
    )
    if scenario.get("state_adjustment"):
        kwargs["state_adjustment"] = scenario["state_adjustment"]
    if scenario.get("dependent_exemptions"):
        kwargs["dependent_exemptions"] = scenario["dependent_exemptions"]
    if scenario.get("taxable_interest"):
        kwargs["taxable_interest"] = scenario["taxable_interest"]
    if scenario.get("ordinary_dividends"):
        kwargs["ordinary_dividends"] = scenario["ordinary_dividends"]
    kwargs["backend"] = scenario.get("backend") or "ots"
    kwargs["allow_unvalidated"] = kwargs["backend"] == "graph"
    if scenario.get("state_facts"):
        kwargs["state_facts"] = scenario["state_facts"]
    result = evaluate_return(**kwargs)

    assert (
        scenario["expected_federal_min"]
        <= result.federal_total_tax
        <= scenario["expected_federal_max"]
    ), (
        f"Federal tax {result.federal_total_tax} not in expected range "
        f"[{scenario['expected_federal_min']}, {scenario['expected_federal_max']}]"
    )

    if "expected_state_min" not in scenario:
        return
    assert (
        scenario["expected_state_min"]
        <= result.state_total_tax
        <= scenario["expected_state_max"]
    ), (
        f"State tax {result.state_total_tax} not in expected range "
        f"[{scenario['expected_state_min']}, {scenario['expected_state_max']}]"
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    AL_SCENARIOS,
    ids=lambda s: f"AL-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_al_tax_ranges(scenario):
    """Sanity check: AL tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    AZ_SCENARIOS,
    ids=lambda s: f"AZ-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_az_tax_ranges(scenario):
    """Sanity check: AZ tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.parametrize(
    "scenario",
    NY_SCENARIOS,
    ids=lambda s: f"NY-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
@pytest.mark.requires_ots
def test_ny_tax_ranges(scenario):
    """Sanity check: NY tax falls within expected ranges."""
    _run_range_scenario(scenario)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MA_SCENARIOS,
    ids=lambda s: f"MA-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ma_tax_ranges(scenario):
    """Sanity check: MA tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    GA_SCENARIOS,
    ids=lambda s: f"GA-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ga_tax_ranges(scenario):
    """Sanity check: GA tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MD_SCENARIOS,
    ids=lambda s: f"MD-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_md_tax_ranges(scenario):
    """Sanity check: MD tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MO_SCENARIOS,
    ids=lambda s: f"MO-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_mo_tax_ranges(scenario):
    """Sanity check: MO tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MT_SCENARIOS,
    ids=lambda s: f"MT-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_mt_tax_ranges(scenario):
    """Sanity check: MT tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    RI_SCENARIOS,
    ids=lambda s: f"RI-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ri_tax_ranges(scenario):
    """Sanity check: RI tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    ND_SCENARIOS,
    ids=lambda s: f"ND-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_nd_tax_ranges(scenario):
    """Sanity check: ND tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    NH_SCENARIOS,
    ids=lambda s: (
        f"NH-{s['year']}-{s['filing_status']}-{s['w2_income']}-{s.get('taxable_interest', 0)}"
    ),
)
def test_nh_tax_ranges(scenario):
    """Sanity check: NH tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MN_SCENARIOS,
    ids=lambda s: f"MN-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_mn_tax_ranges(scenario):
    """Sanity check: MN tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    PA_SCENARIOS,
    ids=lambda s: f"PA-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_pa_tax_ranges(scenario):
    """Sanity check: PA tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    SC_SCENARIOS,
    ids=lambda s: f"SC-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_sc_tax_ranges(scenario):
    """Sanity check: SC tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MI_SCENARIOS,
    ids=lambda s: f"MI-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_mi_tax_ranges(scenario):
    """Sanity check: MI tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    NJ_SCENARIOS,
    ids=lambda s: f"NJ-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_nj_tax_ranges(scenario):
    """Sanity check: NJ tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    NC_SCENARIOS,
    ids=lambda s: f"NC-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_nc_tax_ranges(scenario):
    """Sanity check: NC tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    OH_SCENARIOS,
    ids=lambda s: f"OH-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_oh_tax_ranges(scenario):
    """Sanity check: OH tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    VA_SCENARIOS,
    ids=lambda s: f"VA-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_va_tax_ranges(scenario):
    """Sanity check: VA tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    WI_SCENARIOS,
    ids=lambda s: f"WI-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_wi_tax_ranges(scenario):
    """Sanity check: WI tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    VT_SCENARIOS,
    ids=lambda s: f"VT-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_vt_tax_ranges(scenario):
    """Sanity check: VT tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    IL_SCENARIOS,
    ids=lambda s: f"IL-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_il_tax_ranges(scenario):
    """Sanity check: IL tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    IN_SCENARIOS,
    ids=lambda s: f"IN-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_in_tax_ranges(scenario):
    """Sanity check: IN tax falls within expected ranges (graph backend)."""
    # county_code is required; 0 (no county tax) keeps the ranges' state tax only.
    scenario_with_backend = {
        **scenario,
        "backend": "graph",
        "allow_unvalidated": True,
        "state_facts": IN(county_code=0),
    }
    _run_range_scenario(scenario_with_backend)


CO_SCENARIOS = [
    {
        "year": 2024,
        "state": "CO",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 2400,
        "expected_state_max": 2700,
    },
    {
        "year": 2024,
        "state": "CO",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 5500,
        "expected_state_max": 6000,
    },
    {
        "year": 2024,
        "state": "CO",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 6700,
        "expected_state_max": 7500,
    },
    # 2025: Rate increased from 4.25% to 4.4% (TABOR refund expired)
    {
        "year": 2025,
        "state": "CO",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 7600,
        "expected_federal_max": 9800,
        "expected_state_min": 2280,
        "expected_state_max": 2800,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    CO_SCENARIOS,
    ids=lambda s: f"CO-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_co_tax_ranges(scenario):
    """Sanity check: CO tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


CT_SCENARIOS = [
    {
        "year": 2024,
        "state": "CT",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2700,
        "expected_federal_max": 2900,
        "expected_state_min": 1200,
        "expected_state_max": 1400,
    },
    {
        "year": 2024,
        "state": "CT",
        "filing_status": "Single",
        "w2_income": 90000,
        "expected_federal_min": 11600,
        "expected_federal_max": 11700,
        "expected_state_min": 4000,
        "expected_state_max": 4400,
    },
    {
        "year": 2024,
        "state": "CT",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8300,
        "expected_state_min": 3800,
        "expected_state_max": 4200,
    },
    {
        "year": 2025,
        "state": "CT",
        "filing_status": "Single",
        "w2_income": 90000,
        "expected_federal_min": 10800,
        "expected_federal_max": 12000,
        "expected_state_min": 3800,
        "expected_state_max": 4400,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    CT_SCENARIOS,
    ids=lambda s: f"CT-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ct_tax_ranges(scenario):
    """Sanity check: CT tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    DC_SCENARIOS,
    ids=lambda s: f"DC-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_dc_tax_ranges(scenario):
    """Sanity check: DC tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


DE_SCENARIOS = [
    {
        "year": 2024,
        "state": "DE",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 2100,
        "expected_state_max": 2300,
    },
    {
        "year": 2024,
        "state": "DE",
        "filing_status": "Single",
        "w2_income": 80000,
        "expected_federal_min": 9300,
        "expected_federal_max": 9500,
        "expected_state_min": 3900,
        "expected_state_max": 4200,
    },
    {
        "year": 2024,
        "state": "DE",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8200,
        "expected_state_min": 5000,
        "expected_state_max": 5300,
    },
    {
        "year": 2025,
        "state": "DE",
        "filing_status": "Single",
        "w2_income": 80000,
        "expected_federal_min": 8800,
        "expected_federal_max": 9400,
        "expected_state_min": 3700,
        "expected_state_max": 4200,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    DE_SCENARIOS,
    ids=lambda s: f"DE-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_de_tax_ranges(scenario):
    """Sanity check: DE tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


KS_SCENARIOS = [
    {
        "year": 2024,
        "state": "KS",
        "filing_status": "Single",
        "w2_income": 50000,
        "dependent_exemptions": 9160.0,  # Personal exemption only (std deduction auto-computed)
        "expected_federal_min": 3950,
        "expected_federal_max": 4200,
        "expected_state_min": 1800,
        "expected_state_max": 2200,
    },
    {
        "year": 2024,
        "state": "KS",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "dependent_exemptions": 18320.0,  # Personal exemption only (std deduction auto-computed)
        "expected_federal_min": 7800,
        "expected_federal_max": 8300,
        "expected_state_min": 3700,
        "expected_state_max": 4200,
    },
    {
        "year": 2024,
        "state": "KS",
        "filing_status": "Head_of_House",
        "w2_income": 60000,
        "dependent_exemptions": 9160.0,  # Personal exemption only (std deduction auto-computed)
        "expected_federal_min": 4000,
        "expected_federal_max": 4500,
        "expected_state_min": 2200,
        "expected_state_max": 2600,
    },
    {
        "year": 2025,
        "state": "KS",
        "filing_status": "Single",
        "w2_income": 80000,
        "dependent_exemptions": 9160.0,  # Personal exemption only (std deduction auto-computed)
        "expected_federal_min": 8700,
        "expected_federal_max": 9500,
        "expected_state_min": 3200,
        "expected_state_max": 3900,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    KS_SCENARIOS,
    ids=lambda s: f"KS-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ks_tax_ranges(scenario):
    """Sanity check: KS tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


KY_SCENARIOS = [
    {
        "year": 2024,
        "state": "KY",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 8000,
        "expected_federal_max": 10000,
        "expected_state_min": 2600,
        "expected_state_max": 3100,
    },
    {
        "year": 2024,
        "state": "KY",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24000,
        "expected_federal_max": 28000,
        "expected_state_min": 5600,
        "expected_state_max": 6200,
    },
    {
        "year": 2024,
        "state": "KY",
        "filing_status": "Married/Joint",
        "w2_income": 200000,
        "expected_federal_min": 27000,
        "expected_federal_max": 29000,
        "expected_state_min": 7500,
        "expected_state_max": 8200,
    },
    # 2025: Rate unchanged at 4%, standard deduction increased from $3,160 to $3,270
    {
        "year": 2025,
        "state": "KY",
        "filing_status": "Single",
        "w2_income": 75000,
        "expected_federal_min": 7600,
        "expected_federal_max": 9800,
        "expected_state_min": 2395,
        "expected_state_max": 3095,
    },
]

LA_SCENARIOS = [
    # 2024: Progressive 3-bracket system (1.85%, 3.5%, 4.25%)
    # The mandatory personal/spouse exemption is derived when no total is supplied.
    {
        "year": 2024,
        "state": "LA",
        "filing_status": "Single",
        "w2_income": 25000,
        # Official LA table: row 25,000-25,250, Single column 1 = $590.
        # docs/validation/state-fixtures/LA-2024.md records the published cell.
        # This row stays in the 3.5% bracket. Graph minus table is
        # 3.5% * (25,000 - 25,125), with +/- $0.50 printed-row rounding.
        "expected_federal_min": 900,
        "expected_federal_max": 1200,
        "expected_state_min": 590 - 0.035 * 125 - 0.50,
        "expected_state_max": 590 - 0.035 * 125 + 0.50,
    },
    {
        "year": 2024,
        "state": "LA",
        "filing_status": "Single",
        "w2_income": 60000,
        # Mandatory $4,500 exemption comes off the lowest bracket first.
        # The published table continuation is $1,881; see the LA record.
        "expected_federal_min": 4800,
        "expected_federal_max": 5400,
        "expected_state_min": 1850,
        "expected_state_max": 2100,
    },
    {
        "year": 2024,
        "state": "LA",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        # Mandatory $9,000 exemption comes off the lowest bracket first.
        "expected_federal_min": 7500,
        "expected_federal_max": 8500,
        "expected_state_min": 2900,
        "expected_state_max": 3300,
    },
    # 2025: Flat 3% tax with standard deduction ($12,500 Single, $25,000 MFJ)
    {
        "year": 2025,
        "state": "LA",
        "filing_status": "Single",
        "w2_income": 50000,
        # Taxable: $50,000 - $12,500 = $37,500
        # Tax: $37,500 * 0.03 = $1,125
        "expected_federal_min": 3300,
        "expected_federal_max": 4400,
        "expected_state_min": 800,
        "expected_state_max": 1250,
    },
    {
        "year": 2025,
        "state": "LA",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        # Taxable: $100,000 - $25,000 = $75,000
        # Tax: $75,000 * 0.03 = $2,250
        "expected_federal_min": 7000,
        "expected_federal_max": 8700,
        "expected_state_min": 1800,
        "expected_state_max": 2500,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    KY_SCENARIOS,
    ids=lambda s: f"KY-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ky_tax_ranges(scenario):
    """Sanity check: KY tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    LA_SCENARIOS,
    ids=lambda s: f"LA-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_la_tax_ranges(scenario):
    """Sanity check: LA tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


IA_SCENARIOS = [
    {
        "year": 2024,
        "state": "IA",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2700,
        "expected_federal_max": 2900,
        "expected_state_min": 1100,
        "expected_state_max": 1300,
    },
    {
        "year": 2024,
        "state": "IA",
        "filing_status": "Married/Joint",
        "w2_income": 80000,
        "expected_federal_min": 5500,
        "expected_federal_max": 5750,
        "expected_state_min": 2300,
        "expected_state_max": 2500,
    },
    {
        "year": 2025,
        "state": "IA",
        "state_facts": IA(county=77, district=1737),
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3650,
        "expected_federal_max": 4050,
        "expected_state_min": 1050,
        "expected_state_max": 1450,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    IA_SCENARIOS,
    ids=lambda s: f"IA-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ia_tax_ranges(scenario):
    """Sanity check: IA tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


ID_SCENARIOS = [
    {
        "year": 2024,
        "state": "ID",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 1650,
        "expected_state_max": 1850,
    },
    {
        "year": 2024,
        "state": "ID",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7900,
        "expected_federal_max": 8150,
        "expected_state_min": 3350,
        "expected_state_max": 3650,
    },
    {
        "year": 2025,
        "state": "ID",
        "filing_status": "Single",
        "w2_income": 60000,
        "expected_federal_min": 4850,
        "expected_federal_max": 5300,
        "expected_state_min": 1800,
        "expected_state_max": 2250,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    ID_SCENARIOS,
    ids=lambda s: f"ID-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_id_tax_ranges(scenario):
    """Sanity check: ID tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


UT_SCENARIOS = [
    {
        "year": 2024,
        "state": "UT",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4150,
        "expected_state_min": 1300,
        "expected_state_max": 1500,
    },
    {
        "year": 2024,
        "state": "UT",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7900,
        "expected_federal_max": 8150,
        "expected_state_min": 2700,
        "expected_state_max": 2900,
    },
    {
        "year": 2025,
        "state": "UT",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3650,
        "expected_federal_max": 4050,
        "expected_state_min": 1050,
        "expected_state_max": 1450,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    UT_SCENARIOS,
    ids=lambda s: f"UT-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ut_tax_ranges(scenario):
    """Sanity check: UT tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


MS_SCENARIOS = [
    {
        "year": 2024,
        "state": "MS",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3900,
        "expected_federal_max": 4100,
        "expected_state_min": 1400,
        "expected_state_max": 1600,
    },
    {
        "year": 2024,
        "state": "MS",
        "filing_status": "Married/Joint",
        "state_facts": MS(
            taxpayer_adjusted_gross_income=100000, spouse_adjusted_gross_income=0
        ),
        "w2_income": 100000,
        "expected_federal_min": 7900,
        "expected_federal_max": 8200,
        "expected_state_min": 3350,
        "expected_state_max": 3600,
    },
    {
        "year": 2025,
        "state": "MS",
        "filing_status": "Single",
        "w2_income": 60000,
        "expected_federal_min": 4850,
        "expected_federal_max": 5300,
        "expected_state_min": 1550,
        "expected_state_max": 1950,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    MS_SCENARIOS,
    ids=lambda s: f"MS-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ms_tax_ranges(scenario):
    """Sanity check: MS tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


OK_SCENARIOS = [
    {
        "year": 2024,
        "state": "OK",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2700,
        "expected_federal_max": 2950,
        "expected_state_min": 1300,
        "expected_state_max": 1550,
    },
    {
        "year": 2024,
        "state": "OK",
        "filing_status": "Married/Joint",
        "w2_income": 80000,
        "expected_federal_min": 5500,
        "expected_federal_max": 5750,
        "expected_state_min": 2700,
        "expected_state_max": 3000,
    },
    {
        "year": 2025,
        "state": "OK",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3650,
        "expected_federal_max": 4100,
        "expected_state_min": 1550,
        "expected_state_max": 2050,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    OK_SCENARIOS,
    ids=lambda s: f"OK-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ok_tax_ranges(scenario):
    """Sanity check: OK tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


OR_SCENARIOS = [
    {
        "year": 2024,
        "state": "OR",
        "filing_status": "Single",
        "w2_income": 60000,
        "expected_federal_min": 5000,
        "expected_federal_max": 5500,
        "expected_state_min": 4002,
        "expected_state_max": 4002,
    },
    {
        "year": 2024,
        "state": "OR",
        "filing_status": "Single",
        "w2_income": 150000,
        "expected_federal_min": 24500,
        "expected_federal_max": 26000,
        "expected_state_min": 12500,
        "expected_state_max": 13500,
    },
    {
        "year": 2024,
        "state": "OR",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 7800,
        "expected_federal_max": 8300,
        "expected_state_min": 6467,
        "expected_state_max": 6467,
    },
    {
        "year": 2025,
        "state": "OR",
        "filing_status": "Single",
        "w2_income": 80000,
        "expected_federal_min": 8700,
        "expected_federal_max": 9500,
        "expected_state_min": 5442,
        "expected_state_max": 5442,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    OR_SCENARIOS,
    ids=lambda s: f"OR-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_or_tax_ranges(scenario):
    """Retained legacy cases use the archived conditional DOR state arithmetic."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


AR_SCENARIOS = [
    {
        "year": 2024,
        "state": "AR",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2750,
        "expected_federal_max": 2900,
        "expected_state_min": 1000,
        "expected_state_max": 1100,
    },
    {
        "year": 2024,
        "state": "AR",
        "filing_status": "Married/Joint",
        "w2_income": 80000,
        "expected_federal_min": 5500,
        "expected_federal_max": 5750,
        "expected_state_min": 2400,
        "expected_state_max": 2600,
    },
    {
        "year": 2025,
        "state": "AR",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3650,
        "expected_federal_max": 4100,
        "expected_state_min": 1150,
        "expected_state_max": 1550,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    AR_SCENARIOS,
    ids=lambda s: f"AR-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ar_tax_ranges(scenario):
    """Sanity check: AR tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


NM_SCENARIOS = [
    {
        "year": 2024,
        "state": "NM",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2800,
        "expected_federal_max": 2900,
        "expected_state_min": 950,
        "expected_state_max": 980,
    },
    {
        "year": 2024,
        "state": "NM",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 8000,
        "expected_federal_max": 8100,
        "expected_state_min": 3050,
        "expected_state_max": 3100,
    },
    {
        "year": 2025,
        "state": "NM",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3750,
        "expected_federal_max": 4000,
        "expected_state_min": 1030,
        "expected_state_max": 1250,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    NM_SCENARIOS,
    ids=lambda s: f"NM-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_nm_tax_ranges(scenario):
    """Sanity check: NM tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


NE_SCENARIOS = [
    {
        "year": 2024,
        "state": "NE",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2800,
        "expected_federal_max": 2850,
        "expected_state_min": 1180,
        "expected_state_max": 1210,
    },
    {
        "year": 2024,
        "state": "NE",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 8000,
        "expected_federal_max": 8100,
        "expected_state_min": 3440,
        "expected_state_max": 3480,
    },
    {
        "year": 2025,
        "state": "NE",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3750,
        "expected_federal_max": 4000,
        "expected_state_min": 1460,
        "expected_state_max": 1690,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    NE_SCENARIOS,
    ids=lambda s: f"NE-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_ne_tax_ranges(scenario):
    """Sanity check: NE tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


HI_SCENARIOS = [
    # The $1,144 per-exemption base (self, MFJ spouse) is derived by the graph.
    # State windows: published HI Tax Table rows, looked up non-blind (b72.33);
    # docs/validation/state-fixtures/HI-2024-2025.md, Part C. Graph minus table
    # is rate * (TI - row midpoint) + (exact - printed bracket base), +/- $0.50
    # (tenforty-tj2.20).
    {
        "year": 2024,
        "state": "HI",
        "filing_status": "Single",
        "w2_income": 60000,
        # TI 60,000 - 4,400 - 1,144 = 54,456; row 54,450-54,500 S/MFS = $3,748.
        "expected_federal_min": 5150,
        "expected_federal_max": 5250,
        "expected_state_min": 3748 + 0.0825 * (54_456 - 54_475) - 0.40 - 0.50,
        "expected_state_max": 3748 + 0.0825 * (54_456 - 54_475) - 0.40 + 0.50,
    },
    {
        "year": 2024,
        "state": "HI",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        # TI 100,000 - 8,800 - 2,288 = 88,912; row 88,900-88,950 MFJ = $5,868.
        "expected_federal_min": 8000,
        "expected_federal_max": 8100,
        "expected_state_min": 5868 + 0.079 * (88_912 - 88_925) + 0.20 - 0.50,
        "expected_state_max": 5868 + 0.079 * (88_912 - 88_925) + 0.20 + 0.50,
    },
    {
        "year": 2025,
        "state": "HI",
        "filing_status": "Single",
        "w2_income": 60000,
        # TI 54,456; 2025 row 54,450-54,500 S/MFS = $3,031.
        "expected_federal_min": 4950,
        "expected_federal_max": 5170,
        "expected_state_min": 3031 + 0.076 * (54_456 - 54_475) + 0.20 - 0.50,
        "expected_state_max": 3031 + 0.076 * (54_456 - 54_475) + 0.20 + 0.50,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    HI_SCENARIOS,
    ids=lambda s: f"HI-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_hi_tax_ranges(scenario):
    """Sanity check: HI tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


WV_SCENARIOS = [
    {
        "year": 2024,
        "state": "WV",
        "filing_status": "Single",
        "w2_income": 40000,
        "expected_federal_min": 2800,
        "expected_federal_max": 2850,
        "expected_state_min": 1235,
        "expected_state_max": 1245,
    },
    {
        "year": 2024,
        "state": "WV",
        "filing_status": "Married/Joint",
        "w2_income": 100000,
        "expected_federal_min": 8000,
        "expected_federal_max": 8100,
        "expected_state_min": 4225,
        "expected_state_max": 4240,
    },
    {
        "year": 2025,
        "state": "WV",
        "filing_status": "Single",
        "w2_income": 50000,
        "expected_federal_min": 3750,
        "expected_federal_max": 4000,
        "expected_state_min": 1405,
        "expected_state_max": 1615,
    },
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "scenario",
    WV_SCENARIOS,
    ids=lambda s: f"WV-{s['year']}-{s['filing_status']}-{s['w2_income']}",
)
def test_wv_tax_ranges(scenario):
    """Sanity check: WV tax falls within expected ranges (graph backend)."""
    scenario_with_backend = {**scenario, "backend": "graph", "allow_unvalidated": True}
    _run_range_scenario(scenario_with_backend)


@pytest.mark.parametrize(
    "state,backend",
    [
        pytest.param("AL", "graph", marks=pytest.mark.requires_graph),
        pytest.param("AR", "graph", marks=pytest.mark.requires_graph),
        pytest.param("AZ", "graph", marks=pytest.mark.requires_graph),
        pytest.param("CA", None, marks=pytest.mark.requires_ots),
        pytest.param("CO", "graph", marks=pytest.mark.requires_graph),
        pytest.param("CT", "graph", marks=pytest.mark.requires_graph),
        pytest.param("DC", "graph", marks=pytest.mark.requires_graph),
        pytest.param("DE", "graph", marks=pytest.mark.requires_graph),
        pytest.param("NY", None, marks=pytest.mark.requires_ots),
        pytest.param("MA", "graph", marks=pytest.mark.requires_graph),
        pytest.param("GA", "graph", marks=pytest.mark.requires_graph),
        pytest.param("HI", "graph", marks=pytest.mark.requires_graph),
        pytest.param("IA", "graph", marks=pytest.mark.requires_graph),
        pytest.param("ID", "graph", marks=pytest.mark.requires_graph),
        pytest.param("IL", "graph", marks=pytest.mark.requires_graph),
        pytest.param("IN", "graph", marks=pytest.mark.requires_graph),
        pytest.param("KS", "graph", marks=pytest.mark.requires_graph),
        pytest.param("KY", "graph", marks=pytest.mark.requires_graph),
        pytest.param("LA", "graph", marks=pytest.mark.requires_graph),
        pytest.param("MD", "graph", marks=pytest.mark.requires_graph),
        pytest.param("ME", "graph", marks=pytest.mark.requires_graph),
        pytest.param("MI", "graph", marks=pytest.mark.requires_graph),
        pytest.param("MS", "graph", marks=pytest.mark.requires_graph),
        pytest.param("MN", "graph", marks=pytest.mark.requires_graph),
        pytest.param("MO", "graph", marks=pytest.mark.requires_graph),
        pytest.param("MT", "graph", marks=pytest.mark.requires_graph),
        pytest.param("NC", "graph", marks=pytest.mark.requires_graph),
        pytest.param("ND", "graph", marks=pytest.mark.requires_graph),
        pytest.param("NE", "graph", marks=pytest.mark.requires_graph),
        pytest.param("NJ", "graph", marks=pytest.mark.requires_graph),
        pytest.param("NM", "graph", marks=pytest.mark.requires_graph),
        pytest.param("OH", "graph", marks=pytest.mark.requires_graph),
        pytest.param("OK", "graph", marks=pytest.mark.requires_graph),
        pytest.param("OR", "graph", marks=pytest.mark.requires_graph),
        pytest.param("PA", "graph", marks=pytest.mark.requires_graph),
        pytest.param("RI", "graph", marks=pytest.mark.requires_graph),
        pytest.param("SC", "graph", marks=pytest.mark.requires_graph),
        pytest.param("UT", "graph", marks=pytest.mark.requires_graph),
        pytest.param("VA", "graph", marks=pytest.mark.requires_graph),
        pytest.param("VT", "graph", marks=pytest.mark.requires_graph),
        pytest.param("WV", "graph", marks=pytest.mark.requires_graph),
        pytest.param("WI", "graph", marks=pytest.mark.requires_graph),
    ],
)
@pytest.mark.requires_ots_reference
def test_state_tax_increases_with_income(state, backend):
    """Verify that state tax increases monotonically with income."""
    incomes = [50000, 100000, 150000, 200000]
    kwargs_base = dict(
        year=2024,
        state=state,
        filing_status="Single",
        eitc_eligible=False,
        backend=backend or "ots",
        allow_unvalidated=True,
        state_facts=credit_neutral_facts(state, "Single"),
    )

    results = [evaluate_return(w2_income=income, **kwargs_base) for income in incomes]

    for i in range(len(results) - 1):
        assert results[i].state_total_tax < results[i + 1].state_total_tax, (
            f"{state} tax did not increase: {results[i].state_total_tax} >= "
            f"{results[i + 1].state_total_tax} for incomes {incomes[i]} vs {incomes[i + 1]}"
        )


@pytest.mark.requires_graph
def test_nh_tax_increases_with_interest():
    """Verify that NH tax increases monotonically with interest income (2024 only)."""
    interest_amounts = [5000, 10000, 20000, 40000]
    kwargs_base = dict(
        year=2024,
        state="NH",
        filing_status="Single",
        w2_income=50000,
        backend="graph",
        allow_unvalidated=True,
    )

    results = [
        evaluate_return(taxable_interest=interest, **kwargs_base)
        for interest in interest_amounts
    ]

    for i in range(len(results) - 1):
        assert results[i].state_total_tax < results[i + 1].state_total_tax, (
            f"NH tax did not increase: {results[i].state_total_tax} >= "
            f"{results[i + 1].state_total_tax} for interest {interest_amounts[i]} vs {interest_amounts[i + 1]}"
        )
