"""Manifest policy, package artifacts and public Python obligation witnesses."""

import ast
import importlib.resources
from pathlib import Path

import pytest

from scripts.check_form_obligations import new_unclassified
from scripts.generate_state_fact_types import (
    DECLARATIONS_OUTPUT,
    OUTPUT,
    render,
    render_declarations,
)
from tenforty import evaluate_return, state_facts
from tenforty.backends import graph
from tenforty.form_manifest import (
    by_jurisdiction,
    limitation_reasons,
    manifest_for,
    manifest_years,
)
from tenforty.graph_scope import IN_SCOPE
from tenforty.models import (
    OTSFilingStatus,
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
)


@pytest.mark.parametrize("year", manifest_years())
def test_shipped_graph_and_concept_catalogue(year):
    """Every public input has one identity or an explicit context exception."""
    manifest = manifest_for(year)
    concepts = manifest["concepts"]
    fields = {concept["field"] for concept in concepts}
    assert len(fields) == len(concepts) == len({concept["id"] for concept in concepts})
    assert fields.isdisjoint(manifest["context_fields"])
    natural_fields = fields - set(manifest["derived_fields"])
    assert natural_fields | set(manifest["context_fields"]) == set(
        TaxReturnInput.model_fields
    )
    assert set(manifest["derived_fields"]) == set(TaxReturnInput.model_computed_fields)
    package = importlib.resources.files("tenforty.forms")
    assert package.joinpath(f"us_tax_graph_{year}.manifest.json").is_file()
    for form in by_jurisdiction(year).values():
        (inventory,) = (
            row for row in manifest["inventory"] if row["form"] == form["form"]
        )
        assert inventory["unclassified"] == []


def _refuses_negative(field) -> bool:
    return any(getattr(rule, "ge", None) == 0 for rule in field.metadata)


@pytest.mark.parametrize("year", manifest_years())
def test_nonnegative_concepts_are_the_amounts_the_model_refuses_below_zero(year):
    """The Rust preparer refuses a negative amount exactly where the public model does.

    A count concept is always refused below zero by its unit, so only Money
    concepts carry the flag. An optional amount, such as a taxable
    distribution, is refused below zero when given.
    """
    concepts = manifest_for(year)["concepts"]
    declared = {c["field"] for c in concepts if c.get("nonnegative_public_amount")}
    refused = {
        name
        for name, field in TaxReturnInput.model_fields.items()
        if field.annotation in (float, float | None) and _refuses_negative(field)
    }
    assert declared == refused
    assert all(
        c["unit"] == "Money" for c in concepts if c.get("nonnegative_public_amount")
    )
    counts = {c["field"] for c in concepts if c["unit"] == "NumberOfPeople"}
    assert {
        name
        for name in counts & set(TaxReturnInput.model_fields)
        if _refuses_negative(TaxReturnInput.model_fields[name])
    } == counts & set(TaxReturnInput.model_fields)


def test_new_unclassified_input_is_detected_on_legacy_forms():
    """Legacy inputs can be migrated incrementally while additions need declarations."""
    original = {"inventory": [{"form": "xy_toy", "unclassified": ["existing"]}]}
    addition = {"inventory": [{"form": "xy_toy", "unclassified": ["existing", "new"]}]}
    assert new_unclassified(original, addition) == [("xy_toy", "new")]
    assert new_unclassified(addition, original) == []


def test_generated_state_fact_types_are_current():
    """The IDE sees the same fields as the runtime model."""
    assert OUTPUT.read_text(encoding="utf-8") == render()
    assert DECLARATIONS_OUTPUT.read_text(encoding="utf-8") == render_declarations()
    for stub in ast.parse(render()).body:
        if isinstance(stub, ast.ClassDef):
            assert {
                entry.target.id
                for entry in stub.body
                if isinstance(entry, ast.AnnAssign)
            } == set(state_facts.MODELS[stub.name].model_fields)


def test_python_state_facts_and_graph_backend_do_not_own_ms_policy():
    """Check for the removed special cases, allowing the public MS class export."""
    for module in (graph, state_facts):
        source = Path(module.__file__).read_text(encoding="utf-8")
        assert "OTSState.MS" not in source
        assert "ms_80105_" not in source
        assert "_MS_" not in source
        assert "_require_ms_" not in source


def test_python_scope_contains_no_reachable_stub():
    """Verified Python return scope cannot include a reachable computation gap."""
    for state, year in IN_SCOPE:
        form = by_jurisdiction(year).get(state.value)
        if form is None:
            continue
        assert all(
            not limitation_reasons(
                year, state.value, status.value, "Python", output["field"]
            )
            for status in OTSFilingStatus
            for output in form["outputs"]
        )


@pytest.mark.requires_graph
def test_resolved_python_runtime_refuses_a_stub_write(monkeypatch):
    """The Python wrapper refuses an assigned stub before the v2 Rust setter."""
    from tenforty import graphlib

    node = "ms_80105_L50_ira"
    declarations = {
        "MS": {"stubs": [{"node": node, "bead": "tenforty-toy"}], "facts": []}
    }
    graph_s = graph._load_resolved_graph(2024)
    native = graphlib.Runtime(graph_s, graphlib.FilingStatus.single())
    native.set(node, 20)
    assert native.eval(node) == 20
    monkeypatch.setattr(graphlib, "by_jurisdiction", lambda _year: declarations)
    wrapper = graphlib.ResolvedRuntime(2024, graphlib.FilingStatus.single())
    with pytest.raises(UnsupportedInputError, match="tenforty-toy") as failure:
        wrapper.set(node, 20)
    assert failure.value.code == "stub_write"
    assert wrapper.eval(node) == 0


@pytest.mark.requires_graph
@pytest.mark.parametrize("value", [-1, 2.5, 2**53 + 1])
def test_resolved_runtime_refuses_count_before_conversion(value):
    """Check the typed discrete domain on the Python raw wrapper."""
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    runtime = ResolvedRuntime(2024, FilingStatus.single())
    with pytest.raises(UnsupportedInputError, match="nonnegative integer") as failure:
        runtime.set("ms_80105_Dependents", value)
    assert failure.value.code == "fact_value_domain"


@pytest.mark.requires_graph
def test_generated_limit_only_restricts_the_dependent_output(monkeypatch):
    """A synthetic stub cannot masquerade as computed tax on the Python surface."""
    node = "ms_80105_L21_tax_after_credits"
    form = by_jurisdiction(2024)["MS"].copy()
    form["stubs"] = [
        {"node": node, "bead": "tenforty-toy", "outputs": ["state_total_tax"]}
    ]
    monkeypatch.setitem(by_jurisdiction(2024), "MS", form)
    assert (
        limitation_reasons(2024, "MS", "Single", "Python", "state_taxable_income") == ()
    )
    assert limitation_reasons(2024, "MS", "Single", "Python", "state_total_tax") == (
        "tenforty-toy",
    )
    with pytest.raises(UnsupportedReturnError, match="state_total_tax") as failure:
        evaluate_return(year=2024, state="MS", backend="graph", w2_income=50_000)
    assert failure.value.code == "limited_output"
    assert failure.value.identifier == "state_total_tax"


@pytest.mark.requires_graph
def test_old_refusal_priority_is_preserved():
    """The required fact comes first, then rejection, then the consistency test."""
    inputs = dict(
        year=2024,
        state="MS",
        filing_status="Married/Joint",
        backend="graph",
        w2_income=40_000,
        state_adjustment=1,
    )
    with pytest.raises(
        UnsupportedInputError, match="taxpayer_adjusted_gross_income"
    ) as missing:
        evaluate_return(**inputs)
    assert missing.value.code == "required_fact"
    facts = state_facts.MS(
        taxpayer_adjusted_gross_income=0, spouse_adjusted_gross_income=0
    )
    with pytest.raises(
        UnsupportedInputError, match="does not read these inputs"
    ) as rejected:
        evaluate_return(**inputs, state_facts=facts)
    assert rejected.value.code == "rejected_concept"
    with pytest.raises(UnsupportedInputError, match="rounding bound") as inconsistent:
        evaluate_return(**(inputs | {"state_adjustment": 0}), state_facts=facts)
    assert inconsistent.value.code == "invariant_failed"


@pytest.mark.requires_graph
def test_reported_baseline_applies_only_when_the_fact_is_absent(monkeypatch):
    """A manifest baseline reports the applied assumption while an override does not."""
    from copy import deepcopy

    form = deepcopy(by_jurisdiction(2024)["MS"])
    fact = next(
        fact for fact in form["facts"] if fact.get("field") == "head_of_family_eligible"
    )
    policy = next(
        policy for policy in fact["policies"] if policy["status"] == "Head_of_House"
    )
    policy["absence"] = "baseline"
    monkeypatch.setitem(by_jurisdiction(2024), "MS", form)
    args = dict(
        year=2024,
        state="MS",
        filing_status="Head_of_House",
        backend="graph",
        w2_income=50_000,
        num_dependents=1,
        num_ctc_dependents=1,
    )
    # W-2 box 16 equals box 1, so the line 38 reading is not reported.
    applied = evaluate_return(**args, state_facts=state_facts.MS(state_wages=50_000))
    ms_records = [r for r in applied.assumptions if r.state == "MS"]
    (record,) = ms_records
    assert record.input_path == "state_facts.MS.head_of_family_eligible"
    assert record.value is True
    assert [r.id for r in applied.assumptions] == [
        "federal.form_2441.care_credit_excluded",
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
        record.id,
    ]
    overridden = evaluate_return(
        **args,
        state_facts=state_facts.MS(head_of_family_eligible=False, state_wages=50_000),
    )
    assert [r.id for r in overridden.assumptions] == [
        "federal.form_2441.care_credit_excluded",
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
    ]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "axis", ["num_dependents", "ms_80105_Dependents", "ms_80105_UsePreparedAGI"]
)
def test_discrete_manifest_axes_are_not_continuous(axis):
    """Natural names, raw names and legacy controls cannot bypass the axis policy."""
    from tenforty import marginal_rate

    with pytest.raises(ValueError, match="Discrete graph inputs"):
        marginal_rate(
            year=2024,
            state="MS",
            w2_income=50_000,
            output="state_total_tax",
            wrt=axis,
        )


@pytest.mark.requires_graph
@pytest.mark.parametrize("value", [False, True])
@pytest.mark.parametrize(
    ("node", "message"),
    [
        ("ms_80105_Dependents", "nonnegative integer"),
        ("ms_80105_TaxpayerAGI", "whole-dollar amount"),
    ],
)
def test_resolved_runtime_refuses_bool_for_numeric_facts(value, node, message):
    """Python booleans are not prepared counts or whole-dollar amounts."""
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    runtime = ResolvedRuntime(2024, FilingStatus.married_joint())
    with pytest.raises(UnsupportedInputError, match=message) as failure:
        runtime.set(node, value)
    assert failure.value.code == "fact_value_domain"
    assert failure.value.identifier == node


@pytest.mark.requires_graph
@pytest.mark.parametrize("value", [False, True])
@pytest.mark.parametrize("fact", ["count", "whole_dollars"])
def test_public_backend_invariant_refuses_bool_for_numeric_operands(value, fact):
    """An unvalidated internal value must fail before a public output is read."""
    if fact == "count":
        inputs = TaxReturnInput(
            year=2024, state="MS", filing_status="Head_of_House", num_dependents=1
        ).model_copy(update={"num_dependents": value})
        inputs._state_facts = {"head_of_family_eligible": True}
        node = "ms_80105_Dependents"
    else:
        inputs = TaxReturnInput(year=2024, state="MS", filing_status="Married/Joint")
        inputs._state_facts = {
            "taxpayer_adjusted_gross_income": value,
            "spouse_adjusted_gross_income": 0.0,
        }
        node = "ms_80105_TaxpayerAGI"
    with pytest.raises(UnsupportedInputError) as failure:
        graph.GraphBackend().evaluate(inputs)
    assert failure.value.code == "fact_value_domain"
    assert failure.value.identifier == node


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "output", ["state_adjusted_gross_income", "state_taxable_income", "state_total_tax"]
)
def test_ms_raw_joint_columns_are_disclosed_as_limited(year, output):
    """Raw lazy reads do not enforce the public two-column requirement."""
    assert limitation_reasons(year, "MS", "Married/Joint", "Raw", output) == (
        "state_facts.MS.taxpayer_adjusted_gross_income",
        "state_facts.MS.spouse_adjusted_gross_income",
    )
    assert limitation_reasons(year, "MS", "Married/Joint", "Python", output) == ()
    assert limitation_reasons(year, "MS", "Single", "Raw", output) == ()
