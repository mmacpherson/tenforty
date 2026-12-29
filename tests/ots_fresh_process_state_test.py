"""An OTS call computes what it would in a fresh process, whatever ran before it.

OTS ships each form as its own program and runs one return per process, so the
initializers of its file-scope variables are the only reset it has. tenforty
runs every return in one process. A return then inherits whatever an earlier
one left in those variables, unless something puts them back.

The case that showed it (tenforty-pc3e): the US 1040 program sets its
file-scope ``Do_SDTW`` when a return has 28%-rate or unrecaptured section 1250
gain, and nothing clears it. A raw form with ``Collectibles`` set it, and the
next ordinary return with a long-term gain took the Schedule D Tax Worksheet
path it does not qualify for, which moved its AMT off zero. ``Do_SchedD``
leaks the same way (tenforty-3yk0): after any return with capital gains, a
later raw 1040 lists Schedule D lines it would not list alone.

The vendored source is not patched. ``ots/amalgamate.py`` lists every mutable
file-scope variable of every OTS program and of each year's shared routines.
The Cython binding copies them when its module is imported, before any
program has run, and copies them back before every native call
(``_restore_fresh_process_state`` in ``ots/ots.template.pyx``). Every public
route to OTS goes through that call.

These tests are metamorphic: the expected value of a call is the same call's
result somewhere it cannot have been contaminated, either alone in a fresh
child process or earlier in the same sequence. No figure here is an expected
tax value.
"""

import json
import subprocess
import sys
from pathlib import Path

import pytest

from tenforty.models import STATE_TO_FORM, OTSFieldKind
from tests.fixtures.ots_reference import REFERENCE_OTS

pytestmark = pytest.mark.requires_ots

REPO_ROOT = Path(__file__).resolve().parents[1]
YEARS = tuple(range(2018, 2026))

_CHILD = """\
import json, sys, warnings
warnings.simplefilter("ignore")
from tests.fixtures.ots_reference import evaluate_return, evaluate_form, reference
from tenforty import _ots_extension


def run(step):
    if step["kind"] == "changed":
        with reference():
            module = _ots_extension.load_ots_module(step["year"])
        return sorted(module._changed_file_scope_state(step["year"], step["form"]))
    if step["kind"] == "form":
        return evaluate_form(
            step["year"],
            federal_form_id=step.get("federal_form", "US_1040"),
            state_form_id=step.get("state_form"),
            federal_form_values=step.get("federal", {}),
            state_form_values=step.get("state", {}),
        )
    return evaluate_return(backend="ots", **step["inputs"]).model_dump(mode="json")

outcomes = []
for step in json.loads(sys.stdin.read()):
    try:
        outcomes.append({"ok": run(step)})
    except Exception as error:
        outcomes.append({"error": f"{type(error).__name__}: {error}"})
print(json.dumps(outcomes))
"""


def _run_in_child(steps):
    """Run the steps in order in one new interpreter; one outcome per step.

    The steps go in on stdin: a year's sweep is longer than a command line
    may be.
    """
    completed = subprocess.run(
        [sys.executable, "-c", _CHILD],
        input=json.dumps(steps),
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        check=True,
        timeout=900,
    )
    return json.loads(completed.stdout.strip().splitlines()[-1])


def _return(**inputs):
    return {"kind": "return", "inputs": inputs}


def _form(year, federal=None, **step):
    return {"kind": "form", "year": year, "federal": federal or {}, **step}


def _assert_each_step_matches_a_fresh_process(steps):
    """Every step succeeds alone, and gives the same outcome in sequence."""
    in_sequence = _run_in_child(steps)
    for step, outcome in zip(steps, in_sequence, strict=True):
        fresh = _run_in_child([step])[0]
        assert "ok" in fresh, (step, fresh)
        assert outcome == fresh, step


def _raw_collectibles(year):
    return _form(year, {"Status": "Single", "D13": 100000, "Collectibles": 100000})


# The two reproductions of tenforty-pc3e, as reported: the wages put the
# ordinary return where the leaked worksheet choice moved its AMT off zero.
_REPORTED = {2018: 42_000.0, 2019: 42_200.0}


@pytest.mark.parametrize("year", sorted(_REPORTED))
def test_an_ordinary_return_is_unchanged_by_a_raw_collectibles_form(year):
    """The reported sequence: an ordinary return, a raw form, the same return."""
    ordinary = _return(
        year=year, w2_income=_REPORTED[year], long_term_capital_gains=100_000.0
    )
    steps = [ordinary, _raw_collectibles(year), ordinary]
    before, raw, after = _run_in_child(steps)
    assert "ok" in before and "ok" in raw, (before, raw)
    assert after == before
    _assert_each_step_matches_a_fresh_process(steps)


@pytest.mark.parametrize("year", sorted(_REPORTED))
def test_the_raw_collectibles_form_does_leave_the_worksheet_flag_set(year):
    """Controls the tests above: the vendored program still leaves the flag behind.

    The diagnostic names what the last run of a program left changed. If this
    stops naming ``Do_SDTW``, the reproduction above no longer exercises the
    restore and needs another witness; the restore itself stays, because OTS
    still relies on one process per return.
    """
    changed = {"kind": "changed", "year": year, "form": "US_1040"}
    fresh, _, after = _run_in_child([changed, _raw_collectibles(year), changed])
    flag = f"OpenTaxSolver{year}::taxsolve_US_1040_{year}::Do_SDTW"
    assert fresh == {"ok": []}
    assert flag in after["ok"]


def test_a_wage_only_return_is_unchanged_by_a_raw_collectibles_form():
    """2019: the leaked flag sent a return with no gains through the worksheet."""
    wages = _return(year=2019, w2_income=80_000.0)
    _assert_each_step_matches_a_fresh_process([wages, _raw_collectibles(2019), wages])


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize("line", ["Collectibles", "D19"])
def test_a_2025_raw_form_is_unchanged_by_a_raw_special_rate_gain(line):
    """2025 reads both lines; either moved a later raw form's Form 6251 lines."""
    base = {"Status": "Single", "L1a": 90000, "D13": 50000}
    later = _form(2025, base)
    steps = [later, _form(2025, base | {line: 700}), later]
    _assert_each_step_matches_a_fresh_process(steps)


@pytest.mark.parametrize("year", YEARS)
def test_a_raw_form_is_unchanged_by_an_earlier_return_with_gains(year):
    """tenforty-3yk0: ``Do_SchedD`` made a later raw 1040 list Schedule D lines."""
    wages = "L1a" if year >= 2022 else "L1"
    raw = _form(year, {"Status": "Single", wages: 60000})
    gains = _return(year=year, w2_income=50_000.0, long_term_capital_gains=20_000.0)
    _assert_each_step_matches_a_fresh_process([raw, gains, raw])


def test_a_raw_form_keeps_its_tax_after_a_typed_return_with_gains():
    """A typed return before a raw one moved the raw form's tax, not only its lines.

    2019: the raw form has moving expenses (Schedule 1 line 13) and no
    gains. With ``Do_SchedD`` left set it took its capital-gain worksheet
    from an empty Schedule D.
    """
    raw = _form(2019, {"Status": "Single", "L1": 80000, "S1_13": 20000})
    gains = _return(year=2019, w2_income=50_000.0, long_term_capital_gains=20_000.0)
    _assert_each_step_matches_a_fresh_process([gains, raw])


def _controls(year):
    """List returns and raw forms whose results an earlier call must not move."""
    wages = "L1a" if year >= 2022 else "L1"
    return [
        _return(year=year, w2_income=42_000.0, long_term_capital_gains=100_000.0),
        _return(
            year=year,
            w2_income=60_000.0,
            qualified_dividends=8_000.0,
            ordinary_dividends=9_000.0,
        ),
        _return(year=year, w2_income=300_000.0, filing_status="Married/Joint"),
        _form(year, {"Status": "Single", wages: 90000, "D13": 50000}),
        _form(year, {"Status": "Single"}),
    ]


_STATUSES = ("Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)")
_LOUD = {OTSFieldKind.NUMBER: 100000, OTSFieldKind.BOOLEAN: "Y"}
_FIELD_STRIDE = 7
# Lines the survey behind tenforty-pc3e found to leave state a later return
# read: the worksheet flags, the age flags and the Schedule D flag.
_KNOWN_TO_LEAK = ("Collectibles", "D19", "D13", "L3a", "You_65+Over?")


def _perturbing_calls(year):
    """Raw forms and returns chosen to set as much file-scope state as they can.

    Every seventh amount or yes/no line of the 1040 template and every line
    known to leak, alone and on top of wages and a long-term gain; every line
    together; each filing status; and a return in each state OTS computes
    that year.
    """
    wages = "L1a" if year >= 2022 else "L1"
    base = {"Status": "Single", wages: 90000, "D13": 50000}
    fields = [
        field
        for field in REFERENCE_OTS.forms[(year, "US_1040")].fields
        if field.kind in _LOUD
    ]
    calls = []
    sampled = fields[::_FIELD_STRIDE]
    sampled += [
        field
        for field in fields
        if field.key in _KNOWN_TO_LEAK and field not in sampled
    ]
    for field in sampled:
        calls.append(_form(year, {"Status": "Single", field.key: _LOUD[field.kind]}))
        calls.append(_form(year, base | {field.key: _LOUD[field.kind]}))
    calls.append(_form(year, {field.key: _LOUD[field.kind] for field in fields}))
    calls += [_form(year, base | {"Status": status}) for status in _STATUSES]
    calls += [
        _return(
            year=year,
            state=state.value,
            filing_status="Married/Joint",
            w2_income=130_000.0,
            long_term_capital_gains=40_000.0,
            num_dependents=1,
        )
        for state, form in STATE_TO_FORM.items()
        if (year, form) in REFERENCE_OTS.forms
    ]
    return calls


@pytest.mark.parametrize("year", YEARS)
def test_no_earlier_call_moves_a_later_one(year):
    """Controls, then each perturbing call followed by the controls again.

    The first round of controls is checked against a fresh process, and every
    later round against the first. A perturbing call may itself be refused or
    fail; it has still run whatever it ran.
    """
    controls = _controls(year)
    steps = list(controls)
    perturbing = _perturbing_calls(year)
    for call in perturbing:
        steps += [call, *controls]
    outcomes = _run_in_child(steps)
    first = outcomes[: len(controls)]
    for control, outcome in zip(controls, first, strict=True):
        assert "ok" in outcome, (control, outcome)
        assert outcome == _run_in_child([control])[0], control
    rounds = len(controls) + 1
    for index, call in enumerate(perturbing):
        start = len(controls) + index * rounds + 1
        assert outcomes[start : start + len(controls)] == first, call


def test_a_federal_program_does_not_move_a_state_one_through_shared_routines():
    """Each year's programs share one set of routines and their file-scope state."""
    year = 2019
    state = _form(
        year, {"Status": "Single", "L1": 80000}, state_form="CA_540", state={}
    )
    steps = [state, _raw_collectibles(year), state]
    _assert_each_step_matches_a_fresh_process(steps)
