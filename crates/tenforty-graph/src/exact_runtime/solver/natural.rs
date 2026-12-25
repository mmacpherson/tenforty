use super::*;

#[derive(Clone, Copy)]
pub(super) struct Bindings {
    pub wages: NodeId,
    pub self_employment: NodeId,
    pub qualified_dividends: NodeId,
    pub ordinary_dividends: NodeId,
    pub se_wages: NodeId,
    /// The filer's own Schedule SE profit: a copy of the household business
    /// income, or on a return split by spouse the filer's own amount.
    pub filer_profit: Option<NodeId>,
    /// The spouse's Schedule SE profit, present only on a return split by
    /// spouse, where the household business income is the pair's sum.
    pub spouse_profit: Option<NodeId>,
}

impl Bindings {
    fn natural(self) -> [NodeId; 4] {
        [
            self.wages,
            self.self_employment,
            self.qualified_dividends,
            self.ordinary_dividends,
        ]
    }
}

/// Fixed context and source values, before any monetary preparation.
/// Node bindings and Require selection are supplied by the verified mapping owner.
pub(super) struct NaturalRow<'a> {
    pub graph: &'a ExactGraph,
    pub status: FilingStatus,
    pub inputs: &'a [(NodeId, Amount)],
    pub bindings: Bindings,
    pub require: &'a [&'a str],
    pub federal: Option<&'a federal::BoundFederal<'a>>,
    pub state: Option<&'a state_recipe::StateRecipe>,
}

#[cfg(test)]
pub(super) fn solve_natural(
    row: NaturalRow<'_>,
    outputs: &[NodeId],
    axis: NodeId,
    config: Config,
) -> Outcome {
    let runtime = ExactRuntime::new(row.graph, row.status);
    solve_with_row(&runtime, outputs, &[axis], config, Some(&row))
}

impl NaturalRow<'_> {
    pub(super) fn point(&self, outputs: &[NodeId], meter: &WorkMeter) -> Result<Exact, Failure> {
        use crate::structured_error::ErrorStage;
        let snapshot = (|| {
            validate_outputs(self.graph, outputs, meter)?;
            self.validate(None, meter)?;
            self.prepare(None, meter)
        })()
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        let conditional = self
            .state
            .map_or(&[][..], |state| state.conditional.as_slice());
        evaluate_prepared(snapshot, outputs, self.require, conditional, meter)
    }

    pub(super) fn validate(&self, axis: Option<NodeId>, meter: &WorkMeter) -> Result<(), Failure> {
        let natural = self.bindings.natural();
        if let Some(axis) = axis {
            let plain = self.federal.is_some_and(|federal| federal.plain_axis(axis));
            if !natural.contains(&axis) && !plain {
                return Err(Failure::Invalid("invalid_axis", Some(axis)));
            }
            if plain {
                self.charge(axis, meter)?;
                // A federal amount writes an input; a state-only natural writes
                // its bound, writable fact.
                let op = self.graph.data.nodes.get(&axis).map(|entry| &entry.op);
                let writable = match op {
                    Some(Op::Input) => true,
                    Some(Op::Fact { .. }) => self.graph.data.writable_fact(axis)?.is_some(),
                    _ => false,
                };
                if !writable {
                    return Err(Failure::Invalid("invalid_axis", Some(axis)));
                }
            }
        }
        let mut seen = HashSet::new();
        let owners = [self.bindings.filer_profit, self.bindings.spouse_profit];
        for node in natural
            .into_iter()
            .chain([self.bindings.se_wages])
            .chain(owners.into_iter().flatten())
        {
            self.charge(node, meter)?;
            let op = self.graph.data.nodes.get(&node).map(|entry| &entry.op);
            // The preparation-owned carriers must not be presence-bearing
            // Facts. Lifting a carrier would falsely assert a supplied fact.
            if !matches!(op, Some(Op::Input)) || !seen.insert(node) {
                return Err(Failure::Invalid("invalid_axis", Some(node)));
            }
        }
        seen.clear();
        for &(node, _) in self.inputs {
            self.charge(node, meter)?;
            if node == self.bindings.se_wages || !seen.insert(node) {
                return Err(Failure::Invalid("invalid_config", Some(node)));
            }
            self.graph.data.writable_fact(node)?;
            if !matches!(
                self.graph.data.nodes.get(&node).map(|entry| &entry.op),
                Some(Op::Input | Op::Import { .. } | Op::Fact { .. })
            ) {
                return Err(EvalError::NonWritableNode(self.graph.data.node_label(node)).into());
            }
        }
        Ok(())
    }

    pub(super) fn prepare(
        &self,
        overlay: Option<(NodeId, &Exact)>,
        meter: &WorkMeter,
    ) -> Result<ExactRuntime<'_>, Failure> {
        let prepared = self.prepare_raw(overlay, meter)?;
        self.finish_prepare(prepared, overlay.map(|(axis, _)| axis), meter)
    }

    pub(super) fn prepare_raw(
        &self,
        overlay: Option<(NodeId, &Exact)>,
        meter: &WorkMeter,
    ) -> Result<HashMap<NodeId, Exact>, Failure> {
        let graph = &self.graph.data;
        let mut prepared = HashMap::new();
        for (node, raw) in self.inputs {
            self.charge(*node, meter)?;
            if !overlay.is_some_and(|(axis, _)| *node == axis) {
                let value = raw.read(Self::site(*node, meter), meter)?;
                graph.validate_set(*node, &value)?;
                prepared.insert(*node, value);
            }
        }
        if let Some(federal) = self.federal {
            federal.populate_raw(&mut prepared, overlay.map(|(axis, _)| axis), meter)?;
        }
        if let Some((axis, coordinate)) = overlay {
            meter
                .charge_estimate(coordinate.bits())
                .ok_or_else(|| Self::site(axis, meter).limit())?;
            graph.validate_set(axis, coordinate)?;
            if let Some(federal) = self.federal {
                federal.check_axis_value(axis, coordinate, meter)?;
            }
            prepared.insert(axis, coordinate.clone());
        }

        Ok(prepared)
    }

    pub(super) fn finish_prepare(
        &self,
        mut prepared: HashMap<NodeId, Exact>,
        axis: Option<NodeId>,
        meter: &WorkMeter,
    ) -> Result<ExactRuntime<'_>, Failure> {
        let graph = &self.graph.data;
        let bindings = self.bindings;
        self.prepare_owners(&mut prepared, meter)?;
        let se_wages = if bindings.spouse_profit.is_some() {
            // A return split by spouse carries the filer's own covered wages.
            self.source(&prepared, bindings.se_wages, meter)?
        } else if self.se_wage_carrier_active(&prepared, meter)? {
            self.source(&prepared, bindings.wages, meter)?
        } else {
            Exact::zero()
        };
        self.charge(bindings.se_wages, meter)?;
        graph.validate_set(bindings.se_wages, &se_wages)?;
        prepared.insert(bindings.se_wages, se_wages);

        let (qualified, _, order) = self.dividend_comparison(&prepared, meter)?;
        if order == Ordering::Greater {
            self.charge(bindings.ordinary_dividends, meter)?;
            graph.validate_set(bindings.ordinary_dividends, &qualified)?;
            prepared.insert(bindings.ordinary_dividends, qualified);
        }
        if let Some(federal) = self.federal {
            federal.fanout(&mut prepared, meter)?;
        }
        if let Some(state) = self.state {
            state.apply(self.graph, &mut prepared, axis, meter)?;
        }
        Ok(ExactRuntime {
            graph: self.graph,
            status: self.status,
            limits: meter.limits,
            inputs: prepared,
        })
    }

    /// Write the filer's Schedule SE profit, or on a return split by spouse
    /// the household business income as the pair's sum, read as the float
    /// the public lowering passes.
    fn prepare_owners(
        &self,
        prepared: &mut HashMap<NodeId, Exact>,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        let bindings = self.bindings;
        let Some(filer_node) = bindings.filer_profit else {
            return Ok(());
        };
        let graph = &self.graph.data;
        let (node, value) = match bindings.spouse_profit {
            Some(spouse_node) => {
                let filer = self.source(prepared, filer_node, meter)?;
                let spouse = self.source(prepared, spouse_node, meter)?;
                let site = Self::site(bindings.self_employment, meter);
                let sum = filer.add(&spouse, site)?;
                let float = sum
                    .to_f64(meter)
                    .map_err(|kind| Failure::Invalid(kind, Some(bindings.self_employment)))?;
                let decimal =
                    crate::canonical_float::canonical_f64_decimal(float).map_err(|_| {
                        Failure::Invalid("nonfinite_input", Some(bindings.self_employment))
                    })?;
                let value = Exact::from_decimal(decimal, meter).map_err(|_| {
                    Failure::Invalid("resource_limit", Some(bindings.self_employment))
                })?;
                (bindings.self_employment, value)
            }
            None => (
                filer_node,
                self.source(prepared, bindings.self_employment, meter)?,
            ),
        };
        self.charge(node, meter)?;
        graph.validate_set(node, &value)?;
        prepared.insert(node, value);
        Ok(())
    }

    pub(super) fn se_wage_carrier_active(
        &self,
        raw: &HashMap<NodeId, Exact>,
        meter: &WorkMeter,
    ) -> Result<bool, Failure> {
        let se_node = self.bindings.self_employment;
        let se = self.source(raw, se_node, meter)?;
        Ok(self.status != FilingStatus::MarriedJoint
            && se.compare(&Exact::zero(), Self::site(se_node, meter))? != Some(Ordering::Equal))
    }

    pub(super) fn dividend_comparison(
        &self,
        raw: &HashMap<NodeId, Exact>,
        meter: &WorkMeter,
    ) -> Result<(Exact, Exact, Ordering), Failure> {
        let ordinary_node = self.bindings.ordinary_dividends;
        let qualified = self.source(raw, self.bindings.qualified_dividends, meter)?;
        let ordinary = self.source(raw, ordinary_node, meter)?;
        let order = qualified
            .compare(&ordinary, Self::site(ordinary_node, meter))?
            .expect("exact scalars are ordered");
        Ok((qualified, ordinary, order))
    }

    pub(super) fn source(
        &self,
        prepared: &HashMap<NodeId, Exact>,
        node: NodeId,
        meter: &WorkMeter,
    ) -> Result<Exact, Failure> {
        let bits = prepared.get(&node).map_or(1, Exact::bits);
        meter
            .charge_estimate(bits)
            .ok_or_else(|| Self::site(node, meter).limit())?;
        Ok(self.graph.data.source_value(prepared, self.status, node)?)
    }

    fn charge(&self, node: NodeId, meter: &WorkMeter) -> Result<(), Failure> {
        meter
            .charge(1)
            .ok_or_else(|| Self::site(node, meter).limit().into())
    }

    fn site(node: NodeId, meter: &WorkMeter) -> OperationSite<'_> {
        OperationSite {
            node,
            meter: Some(meter),
        }
    }
}
