//! Bundled graph and manifest bytes for authenticated shipped tax years.

/// Return `(cache_slot, graph_json, manifest_json)` compiled into this crate
/// for a shipped tax year.
pub(crate) fn shipped(year: u16) -> Option<(usize, &'static str, &'static str)> {
    match year {
        2024 => Some((
            0,
            include_str!("../../../src/tenforty/forms/us_tax_graph_2024.json"),
            include_str!("../../../src/tenforty/forms/us_tax_graph_2024.manifest.json"),
        )),
        2025 => Some((
            1,
            include_str!("../../../src/tenforty/forms/us_tax_graph_2025.json"),
            include_str!("../../../src/tenforty/forms/us_tax_graph_2025.manifest.json"),
        )),
        _ => None,
    }
}
