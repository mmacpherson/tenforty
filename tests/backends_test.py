"""Tests for backend abstraction layer."""

import pytest

from tenforty.backends import OTSBackend, available_backends, get_backend
from tenforty.backends.protocol import TaxBackend
from tenforty.mappings import state_natural_to_node
from tenforty.models import OTSState, TaxReturnInput, UnsupportedReturnError


class TestOTSBackend:
    """Tests for OTS backend."""

    @pytest.mark.requires_ots
    def test_ots_backend_is_available(self):
        """OTS backend should be available when otslib is installed."""
        backend = OTSBackend()
        assert backend.is_available()

    def test_ots_backend_implements_protocol(self):
        """OTS backend should implement TaxBackend protocol."""
        backend = OTSBackend()
        assert isinstance(backend, TaxBackend)

    @pytest.mark.requires_ots
    def test_ots_backend_evaluate(self):
        """OTS backend evaluates its years and refuses the graph-only ones."""
        backend = OTSBackend()
        result = backend.evaluate(TaxReturnInput(year=2023, w2_income=100_000))
        assert result.federal_total_tax > 5000
        with pytest.raises(UnsupportedReturnError, match="graph-only"):
            backend.evaluate(TaxReturnInput(year=2024, w2_income=100_000))

    def test_ots_backend_supported_years(self):
        """OTS backend supports 2018-2023; from 2024 the graph is the only engine."""
        backend = OTSBackend()
        assert backend.supported_years == (2018, 2019, 2020, 2021, 2022, 2023)

    def test_ots_backend_gradient_returns_none(self):
        """OTS backend does not support autodiff."""
        backend = OTSBackend()
        tax_input = TaxReturnInput(year=2024, w2_income=100_000)
        result = backend.gradient(tax_input, "total_tax", "w2_income")
        assert result is None

    def test_ots_backend_solve_returns_none(self):
        """OTS backend does not support solver."""
        backend = OTSBackend()
        tax_input = TaxReturnInput(year=2024, w2_income=100_000)
        result = backend.solve(tax_input, "total_tax", 10000, "w2_income")
        assert result is None


class TestBackendSelection:
    """Tests for backend selection logic."""

    @pytest.mark.requires_ots
    def test_available_backends_includes_ots(self):
        """OTS should always be in available backends."""
        backends = available_backends()
        assert "ots" in backends

    @pytest.mark.requires_ots
    def test_get_backend_ots(self):
        """OTS is selected explicitly for its years; its default year is graph-only."""
        assert get_backend("ots", year=2023).name == "ots"
        with pytest.raises(UnsupportedReturnError, match="graph-only"):
            get_backend("ots")

    @pytest.mark.requires_graph
    @pytest.mark.requires_ots
    def test_get_backend_default_is_auto(self):
        """The default backend is "auto": graph in graph years, OTS before."""
        assert get_backend().name == "graph"
        assert get_backend(year=2025).name == "graph"
        assert get_backend(year=2023).name == "ots"

    @pytest.mark.requires_graph
    @pytest.mark.requires_ots
    def test_get_backend_auto_picks_by_year(self):
        """Explicit "auto": graph for 2024, OTS for 2023."""
        assert get_backend("auto").name == "graph"
        assert get_backend("auto", year=2023).name == "ots"


@pytest.mark.requires_graph
class TestGraphBackend:
    """Tests for graph backend (requires graph module)."""

    def test_graph_backend_available(self):
        """Graph backend availability test."""
        from tenforty.backends import GraphBackend

        backend = GraphBackend()
        assert backend.is_available()

    def test_graph_backend_evaluate(self):
        """Graph backend should evaluate tax returns."""
        from tenforty.backends import GraphBackend

        backend = GraphBackend()
        tax_input = TaxReturnInput(year=2024, w2_income=100_000)
        result = backend.evaluate(tax_input)
        assert result.federal_total_tax > 0

    def test_graph_backend_ca_requires_all_imports(self):
        """Graph backend should load full CA import closure."""
        from tenforty import evaluate_return

        result = evaluate_return(
            year=2024,
            state="CA",
            w2_income=100_000,
            backend="graph",
            allow_unvalidated=True,
        )
        assert result.state_total_tax > 0

    def test_graph_backend_gradient(self):
        """Graph backend should compute gradients."""
        from tenforty.backends import GraphBackend

        backend = GraphBackend()
        tax_input = TaxReturnInput(year=2024, w2_income=100_000)
        result = backend.gradient(tax_input, "L24_total_tax", "w2_income")
        assert result is not None
        assert 0 < result < 1

    def test_graph_backend_solve(self):
        """Graph backend should solve for inputs."""
        from tenforty.backends import GraphBackend

        backend = GraphBackend()
        tax_input = TaxReturnInput(year=2024, w2_income=0)
        # 2024 Tax Table row 67,950-68,000, Single: a reportable tax amount.
        result = backend.solve(tax_input, "L24_total_tax", 10_008, "w2_income")
        assert result is not None
        assert result > 0

    def test_graph_backend_integration_resolves_schedule_d(self):
        """Integration test: capital gains flow through Schedule D in the resolved graph."""
        from tenforty.backends import GraphBackend

        backend = GraphBackend()
        # Providing capital gains routes through us_schedule_d
        tax_input = TaxReturnInput(
            year=2024, w2_income=100_000, short_term_capital_gains=5000
        )

        # The resolved per-year graph already wires Schedule D into us_1040, so
        # the gains must reach total tax.
        result = backend.evaluate(tax_input)

        # Verify result is sane (tax should include tax on gains)
        assert result.federal_total_tax > 0

    @pytest.mark.parametrize(
        ("year", "state"),
        [
            (year, state)
            for year in (2024, 2025)
            for state in OTSState
            if "num_dependents" in state_natural_to_node(state, year)
        ],
    )
    def test_dependents_a_state_reads_also_reach_the_federal_return(self, year, state):
        """A state mapping of num_dependents must not be its only destination.

        Accepting the count because a state reads it would silently omit the
        child tax credit if the federal graph did not read it too
        (tenforty-aqx.4.1.6). The federal return reads it through the two
        Schedule 8812 counts derived from it. The Schedule EIC count is never
        derived from it.
        """
        from tenforty.backends import graph

        assert len(graph._lowered_input_nodes("num_dependents", state, year)) == 1
        carriers = graph._federal_carriers("num_dependents")
        assert sorted(
            node for carrier in carriers for node in graph.NATURAL_TO_NODES[carrier]
        ) == [
            "us_form_8812_L1_num_qualifying_children",
            "us_form_8812_L3_num_other_dependents",
        ]
        assert graph._reads_nonzero("num_dependents", ["ca_ftb_3514_L2_num_children"])

    @pytest.mark.parametrize(
        "carrier",
        [
            "schedule_8812_qualifying_children",
            "schedule_8812_other_dependents",
        ],
    )
    def test_federal_law_natural_reaching_only_a_state_is_refused(
        self, monkeypatch, carrier
    ):
        """The guard refuses num_dependents if any federal count is unmapped."""
        from tenforty.backends import graph

        monkeypatch.delitem(graph.NATURAL_TO_NODES, carrier)
        assert not graph._reads_nonzero(
            "num_dependents", ["ca_ftb_3514_L2_num_children"]
        )

    def test_graph_refusal_points_to_ots_only_where_ots_reads_the_input(self):
        """The OTS hint appears only when OTS computes the return and the input."""
        from tenforty import evaluate_return

        with pytest.raises(NotImplementedError) as refusal:
            evaluate_return(
                year=2024,
                w2_income=50_000,
                dependent_exemptions=1.0,
                backend="graph",
            )
        assert "backend='ots'" not in str(refusal.value)

    def test_graph_backend_batch_rejects_unsupported_nonzero_inputs(self):
        """Batch evaluation should be as strict as single-scenario evaluation."""
        from tenforty import evaluate_returns

        with pytest.raises(NotImplementedError, match="Unsupported inputs"):
            evaluate_returns(
                year=2024,
                w2_income=[100_000],
                dependent_exemptions=[100.0],
                backend="graph",
            )
