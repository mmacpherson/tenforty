use super::*;

/// A prepared federal carrier and its authenticated, status-active state target.
#[derive(Clone, Copy)]
pub(super) struct Carrier {
    pub source: NodeId,
    pub target: NodeId,
    /// The original natural field was supplied, before defaults and dividend lift.
    pub supplied: bool,
}

impl Carrier {
    pub(super) fn explicit(&self, axis: Option<NodeId>) -> bool {
        self.supplied || axis == Some(self.source)
    }
}

pub(super) struct StateRecipe {
    pub(super) carriers: Vec<Carrier>,
    /// Declared line-conditional requirements whose fact was not supplied:
    /// the condition line and the fact's public path. Checked on every
    /// prepared point, candidate and replay.
    pub(super) conditional: Vec<(NodeId, String)>,
}

impl StateRecipe {
    /// Copy carriers only after natural derivation has finished. The caller owns
    /// this fresh snapshot and discards it on failure.
    pub(super) fn apply(
        &self,
        graph: &ExactGraph,
        values: &mut HashMap<NodeId, Exact>,
        axis: Option<NodeId>,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        for carrier in &self.carriers {
            let Carrier { source, target, .. } = *carrier;
            let site = OperationSite {
                node: target,
                meter: Some(meter),
            };
            meter.charge(1).ok_or_else(|| site.limit())?;
            if values.contains_key(&target) || graph.data.writable_fact(target)?.is_none() {
                return Err(Failure::Invalid("invalid_config", Some(target)));
            }
            let explicit = carrier.explicit(axis);
            let Some(value) = values.get(&source) else {
                if explicit {
                    return Err(Failure::Invalid("invalid_config", Some(source)));
                }
                continue;
            };
            if !explicit && value.eqv(&Exact::zero(), site)? {
                continue;
            }
            meter
                .charge_estimate(value.bits())
                .ok_or_else(|| site.limit())?;
            graph.data.validate_set(target, value)?;
            values.insert(target, value.clone());
        }
        Ok(())
    }
}
