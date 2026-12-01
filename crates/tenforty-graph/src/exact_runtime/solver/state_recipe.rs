use super::*;

/// A prepared federal carrier and its authenticated, status-active state target.
pub(super) struct Carrier {
    pub source: NodeId,
    pub target: NodeId,
    /// The original natural field was supplied, before defaults and dividend lift.
    pub supplied: bool,
}

pub(super) struct StateRecipe {
    pub(super) carriers: Vec<Carrier>,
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
        for &Carrier {
            source,
            target,
            supplied,
        } in &self.carriers
        {
            let site = OperationSite {
                node: target,
                meter: Some(meter),
            };
            meter.charge(1).ok_or_else(|| site.limit())?;
            if values.contains_key(&target) || graph.data.writable_fact(target)?.is_none() {
                return Err(Failure::Invalid("invalid_config", Some(target)));
            }
            let explicit = supplied || axis == Some(source);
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
