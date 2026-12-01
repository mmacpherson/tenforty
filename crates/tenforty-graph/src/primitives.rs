pub use crate::operations::{
    bracket_tax, marginal_rate, phase_out, phase_out_gradient, tax_table_quantize,
};

#[cfg(test)]
mod tests {
    use super::*;
    use crate::graph::Bracket;

    fn federal_2024_single_brackets() -> Vec<Bracket> {
        vec![
            Bracket {
                threshold: 11600.0,
                rate: 0.10,
            },
            Bracket {
                threshold: 47150.0,
                rate: 0.12,
            },
            Bracket {
                threshold: 100525.0,
                rate: 0.22,
            },
            Bracket {
                threshold: 191950.0,
                rate: 0.24,
            },
            Bracket {
                threshold: 243725.0,
                rate: 0.32,
            },
            Bracket {
                threshold: 609350.0,
                rate: 0.35,
            },
            Bracket {
                threshold: f64::INFINITY,
                rate: 0.37,
            },
        ]
    }

    #[test]
    fn test_bracket_tax_zero_income() {
        let brackets = federal_2024_single_brackets();
        assert_eq!(bracket_tax(&brackets, 0.0), 0.0);
        assert_eq!(bracket_tax(&brackets, -1000.0), 0.0);
    }

    #[test]
    fn test_bracket_tax_first_bracket() {
        let brackets = federal_2024_single_brackets();
        assert_eq!(bracket_tax(&brackets, 10000.0), 1000.0);
    }

    #[test]
    fn test_bracket_tax_second_bracket() {
        let brackets = federal_2024_single_brackets();
        let expected = 11600.0 * 0.10 + (20000.0 - 11600.0) * 0.12;
        let actual = bracket_tax(&brackets, 20000.0);
        assert!((actual - expected).abs() < 0.01);
    }

    #[test]
    fn test_bracket_tax_multiple_brackets() {
        let brackets = federal_2024_single_brackets();
        let expected = 11600.0 * 0.10 + (47150.0 - 11600.0) * 0.12 + (75000.0 - 47150.0) * 0.22;
        let actual = bracket_tax(&brackets, 75000.0);
        assert!((actual - expected).abs() < 0.01);
    }

    #[test]
    fn test_marginal_rate() {
        let brackets = federal_2024_single_brackets();
        assert_eq!(marginal_rate(&brackets, 5000.0), 0.10);
        assert_eq!(marginal_rate(&brackets, 30000.0), 0.12);
        assert_eq!(marginal_rate(&brackets, 75000.0), 0.22);
        assert_eq!(marginal_rate(&brackets, 150000.0), 0.24);
    }

    #[test]
    fn test_phase_out_below_threshold() {
        assert_eq!(phase_out(2000.0, 100000.0, 0.05, 50000.0), 2000.0);
    }

    #[test]
    fn test_phase_out_partial() {
        let result = phase_out(2000.0, 100000.0, 0.05, 110000.0);
        assert_eq!(result, 2000.0 - 10000.0 * 0.05);
    }

    #[test]
    fn test_phase_out_complete() {
        let result = phase_out(2000.0, 100000.0, 0.05, 150000.0);
        assert_eq!(result, 0.0);
    }

    #[test]
    fn legacy_raw_graph_keeps_the_signed_base_behavior() {
        use crate::graph::{ByStatus, FilingStatus, Graph};
        use crate::Runtime;
        use serde_json::json;

        let source = json!({
            "meta": {"schema_version": 2},
            "nodes": {
                "0": {"id": 0, "name": "income", "op": {"type": "input"}},
                "1": {"id": 1, "op": {
                    "type": "phase_out", "agi": 0,
                    "base": {"n": "-2", "d": "1"},
                    "threshold": ByStatus::uniform(json!({"n": "4", "d": "1"})),
                    "rate": {"n": "1", "d": "2"}
                }}
            },
            "inputs": [0], "outputs": [1]
        });
        let graph = Graph::from_json(&source.to_string()).unwrap();
        let mut runtime = Runtime::new(&graph, FilingStatus::Single);
        for (income, expected) in [(3.0, -2.0), (4.0, -2.0), (5.0, 0.0)] {
            runtime.set("income", income).unwrap();
            assert_eq!(runtime.eval_node(1).unwrap(), expected);
        }
    }

    #[test]
    fn test_phase_out_gradient() {
        assert_eq!(phase_out_gradient(2000.0, 100000.0, 0.05, 50000.0), 0.0);
        assert_eq!(phase_out_gradient(2000.0, 100000.0, 0.05, 110000.0), -0.05);
        assert_eq!(phase_out_gradient(2000.0, 100000.0, 0.05, 200000.0), 0.0);
    }
}
