"""Check private decision records with analytic expressions and released routes."""

import pytest

from tests.fixtures.graph_json import upgraded_dumps

pytestmark = pytest.mark.requires_graph


def _uniform(value):
    return dict.fromkeys(
        (
            "single",
            "married_joint",
            "married_separate",
            "head_of_household",
            "qualifying_widow",
        ),
        value,
    )


def _pair(*ops, tables=None):
    from tenforty.graphlib import FilingStatus, Graph, Runtime
    from tenforty.graphlib import graphlib as native

    nodes = {
        "0": dict(id=0, name="x", op=dict(type="input")),
        "1": dict(id=1, name="z", op=dict(type="input")),
    }
    for i, op in enumerate(ops, 2):
        nodes[str(i)] = dict(id=i, op=op)
    last = len(ops) + 1
    nodes[str(last)]["name"] = "out"
    source = upgraded_dumps(
        dict(nodes=nodes, tables=tables or {}, inputs=[0, 1], outputs=[last])
    )
    status = FilingStatus.single()
    return Runtime(Graph.from_json(source), status), native._ExactRuntime(
        native._ExactGraph.from_json(source), status
    )


def test_anonymous_tie_and_unrelated_decisions():
    """Follow the seeded axis, retaining the actual arm even at a tie."""
    for r in _pair(
        dict(type="max", left=1, right=0),
        dict(type="floor", arg=1),
        dict(type="add", left=2, right=3),
    ):
        r.set("x", 1)
        r.set("z", 1)
        before = r.eval("out")
        assert r._decision_trace("out", ["x"]) == {
            2: {"point": ("max", "eq", "1"), "planning": ("max", "eq", "0")}
        }
        assert r._decision_trace("out", ["x", "z"])[2]["planning"] == ("max", "eq", "1")
        assert set(r._decision_trace("out", [])) == {2, 3}
        assert r.eval("out") == before
        r.set("x", 0)
        assert r._decision_trace("out", ["x"])[2]["planning"] == ("max", "gt", "1")


@pytest.mark.parametrize(
    "mode,x,kind", [("floor", -100, "table"), ("round", -75, "round")]
)
def test_downward_table_tie(mode, x, kind):
    """The direction of -x takes the previous bucket at an exact edge."""
    for r in _pair(
        dict(type="neg", arg=0),
        dict(type="tax_table_quantize", arg=2, step=50, output_offset=25, mode=mode),
    ):
        r.set("x", x)
        trace = r._decision_trace("out", ["x"])
        assert trace[3]["point"] == (kind, "eq", "2")
        assert trace[3]["planning"] == (kind, "eq", "1")


def test_planning_probe_and_lazy_arm():
    """The planning tangent can enter a tied branch only if its value agrees."""
    for then, chosen in [(0, "0"), (1, "2")]:
        f, e = _pair(
            dict(type="literal", value=0),
            dict(
                type="tax_table_quantize", arg=0, step=50, output_offset=0, mode="floor"
            ),
            dict(type="if_positive", cond=3, then=then, otherwise=2),
        )
        for r in (f, e):
            r.set("x", 0)
            r.set("z", 1)
            t = r._decision_trace("out", ["x"])
            assert t[4]["point"] == ("positive", "eq", "2")
            assert t[4]["planning"] == ("positive", "eq", chosen)
        assert f.gradient("out", "x") == int(then == 0)
    for r in _pair(
        dict(type="div", left=0, right=1),
        dict(type="if_positive", cond=0, then=2, otherwise=0),
    ):
        r.set("x", -1)
        r.set("z", 0)
        assert set(r._decision_trace("out", ["x"])) == {3}


def test_selected_status_phase_and_bracket():
    """A bracket edge selects its right slope while the phase-out starts."""
    tables = {
        "t": dict(
            brackets=_uniform(
                [dict(threshold=100, rate=0.1), dict(threshold=None, rate=0.2)]
            )
        )
    }
    for r in _pair(
        dict(type="by_status", values=_uniform(0)),
        dict(type="phase_out", agi=2, threshold=_uniform(100), base=10, rate=0.25),
        dict(type="bracket_tax", income=2, table="t"),
        dict(type="add", left=3, right=4),
        tables=tables,
    ):
        r.set("x", 100)
        t = r._decision_trace("out", ["x"])
        assert t[2]["point"] == ("status", "", "0")
        assert t[3]["point"] == ("phase_start", "eq", "full")
        assert t[3]["planning"][2] == "partial"
        assert t[4]["point"] == ("bracket", "eq", "0")
        assert t[4]["planning"] == ("bracket", "eq", "1")
        r.set("x", 140)
        assert r._decision_trace("out", ["x"])[3]["planning"] == (
            "phase_end",
            "eq",
            "zero",
        )


def test_exact_decimal_cancellation_and_observation_only():
    """A rounded binary sum compares above 0.3 while the decimal sum ties."""
    f, e = _pair(
        dict(type="literal", value=0.1),
        dict(type="literal", value=0.3),
        dict(type="add", left=0, right=2),
        dict(type="min", left=4, right=3),
    )
    for r in (f, e):
        r.set("x", 0.2)
    before = f.eval("out"), e.eval("out"), f.gradient("out", "x")
    assert f._decision_trace("out", ["x"])[5]["point"] == ("min", "gt", "3")
    exact = e._decision_trace("out", ["x"])[5]
    assert exact["point"] == ("min", "eq", "4")
    assert exact["planning"] == ("min", "eq", "3")
    for r in (f, e):
        with pytest.raises(ValueError, match="missing"):
            r._decision_trace("out", ["missing"])
    assert before == (f.eval("out"), e.eval("out"), f.gradient("out", "x"))


def test_float_route_distinguishes_a_replay_from_the_active_method():
    """A non-table extremum switches from reverse to forward at equality."""
    f, _ = _pair(dict(type="max", left=0, right=1))
    f.set("z", 2)
    for x, method in [(1, "reverse"), (2, "forward"), (3, "reverse")]:
        f.set("x", x)
        assert f._gradient_method("out", ["x"]) == method


def test_released_gain_tie_and_private_observation():
    """The 2025 Single gain worksheet ties at 64,100 less 15,750.

    Structural check of the exact comparison and cache isolation. Leave the
    float side unconstrained so improving the released rate stays possible.
    """
    from tenforty.backends.graph import GraphBackend, _input_runtime
    from tenforty.models import TaxReturnInput

    row = TaxReturnInput(
        year=2025,
        w2_income=64100,
        ordinary_dividends=465.02,
        qualified_dividends=465.02,
        long_term_capital_gains=42987.34,
    )
    output = "us_1040_L24_total_tax"
    axes = GraphBackend()._input_nodes(row, "w2_income")
    f, _ = _input_runtime(row, exact=False)
    e, _ = _input_runtime(row)
    before = f.gradient_multi(output, axes), f.eval(output), e.eval(output)
    assert f._gradient_method(output, axes) == "directional"
    a = f._decision_trace(output, axes)
    z = e._decision_trace(output, axes)
    assert a and z
    assert any(v["point"] == ("table", "eq", "967") for v in z.values() if "point" in v)
    assert before == (f.gradient_multi(output, axes), f.eval(output), e.eval(output))


def test_exact_planning_sums_before_conversion():
    """Converting the individual slopes first would erase the residual."""
    from tests.fixtures.graph_json import literal

    _, exact = _pair(
        literal("-0.99999999999999999999"),
        dict(type="mul", left=0, right=2),
    )
    exact.set("x", 2)
    assert exact._planning_rate(["out"], ["x"]) == -1
    assert exact._planning_rate(["x", "out"], ["x"]) == 1e-20
    assert exact._planning_rate(["out", "x"], ["x"]) == 1e-20
    assert exact._planning_rates(["out", "x"], [["x"], ["x"]]) == [1e-20, 1e-20]


def test_exact_planning_composes_seeds_before_tie_breaking():
    """max(x + 0.1, z) at (0.2, 0.3) moves by one along (1, 1)."""
    floating, exact = _pair(
        dict(type="literal", value=0.1),
        dict(type="add", left=0, right=2),
        dict(type="max", left=3, right=1),
    )
    for runtime in floating, exact:
        runtime.set("x", 0.2)
        runtime.set("z", 0.3)
    trace = exact._decision_trace("out", ["z"])
    assert trace[4]["planning"] == ("max", "eq", "1")
    assert exact._planning_rate(["out"], ["z"]) == 1
    assert exact._planning_rate(["out"], ["x"]) == 1
    assert exact._planning_rate(["out"], ["x", "z"]) == 1
    assert trace == exact._decision_trace("out", ["z"])
    assert exact.eval("out") == 0.3
    exact.set("z", 0.29)
    assert exact._planning_rate(["out"], ["z"]) == 0


@pytest.mark.parametrize("sign,rate", [(1, 0.2), (-1, -0.1)])
def test_exact_planning_table_motion(sign, rate):
    """Midpoints 75 and 125 straddle the bracket. Whole-dollar rounding passes the slope."""
    _, exact = _pair(
        dict(type="literal", value=sign),
        dict(type="mul", left=0, right=2),
        dict(type="tax_table_quantize", arg=3, step=50, output_offset=25, mode="floor"),
        dict(type="bracket_tax", income=4, table="t"),
        dict(type="tax_table_quantize", arg=5, step=1, output_offset=0, mode="round"),
        tables={
            "t": dict(
                brackets=_uniform(
                    [dict(threshold=100, rate=0.1), dict(threshold=None, rate=0.2)]
                )
            )
        },
    )
    exact.set("x", sign * 100)
    assert exact._planning_rate(["out"], ["x"]) == rate


def test_exact_planning_floor_and_continuous_phase():
    """A step contributes zero. The sloping interval includes only its left edge."""
    _, exact = _pair(
        dict(type="phase_out", agi=0, threshold=_uniform(100), base=10, rate=0.25),
        dict(type="floor", arg=0),
        dict(type="add", left=2, right=3),
    )
    for x, slope in [(99, 0), (100, -0.25), (139, -0.25), (140, 0)]:
        exact.set("x", x)
        assert exact._planning_rate(["out"], ["x"]) == slope


def test_exact_planning_requires_point_and_direction():
    """At x=0, moving right switches arms. Division by zero in either visited arm fails."""
    for otherwise, then in ((0, 2), (2, 0)):
        _, exact = _pair(
            dict(type="div", left=0, right=1),
            dict(type="if_positive", cond=0, then=then, otherwise=otherwise),
        )
        exact.set("x", 0)
        exact.set("z", 0)
        with pytest.raises(ValueError, match=r"[Dd]ivision"):
            exact._planning_rate(["out"], ["x"])
        exact.set("z", 2)
        assert exact._planning_rate(["out"], ["x"]) == (0.5 if then == 2 else 1)


@pytest.mark.parametrize(
    "outputs,axes",
    [
        ([], ["x"]),
        (["out"], []),
        (["missing"], ["x"]),
        (["out"], ["missing"]),
        (["out"], ["out"]),
    ],
)
def test_exact_planning_rejects_bad_requests(outputs, axes):
    """Avoid returning a plausible zero for an unsupported direction."""
    _, exact = _pair(dict(type="add", left=0, right=1))
    exact.set("x", 0)
    exact.set("z", 0)
    with pytest.raises(ValueError):
        exact._planning_rate(outputs, axes)


def test_batched_planning_keeps_tie_choices_local():
    """Changing a fact between calls invalidates the old point."""
    _, exact = _pair(dict(type="max", left=0, right=1))
    exact.set("x", 2)
    exact.set("z", 2)
    groups = [["x"], ["z"], ["x", "z"], ["x", "x"], ["z"]]
    assert exact._planning_rates(["out"], groups) == [1, 1, 1, 2, 1]
    exact.set("z", 3)
    assert exact._planning_rates(["out"], groups) == [0, 1, 1, 0, 1]
    assert exact._planning_rates(["out"], []) == []


def test_batched_planning_local_errors():
    """Only increasing x visits the zero denominator on the right."""
    _, exact = _pair(
        dict(type="div", left=0, right=1),
        dict(type="if_positive", cond=0, then=2, otherwise=1),
    )
    exact.set("x", 0)
    exact.set("z", 0)
    assert exact._planning_rates(
        ["out"], [["z"], ["x"], ["z", "missing"], [], ["out"], ["z"]]
    ) == [1, None, None, None, None, 1]
    with pytest.raises(ValueError):
        exact._planning_rates([], [["x"]])
    with pytest.raises(ValueError, match="missing"):
        exact._planning_rates(["missing"], [["x"]])
