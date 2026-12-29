//! Locally affine source certificates for the existing natural preparation.
use super::{natural::*, state_recipe::Carrier, *};
use crate::exact_runtime::directional::{DirectionalValue, PreparedDirection, SourceSide};
use crate::fact::IntegerExpr;
use crate::graph::Invariant;
use crate::operations::certified::Motion;
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
use std::collections::BTreeMap;

#[derive(Clone, Copy)]
pub(super) enum Direction {
    Positive,
    Negative,
}

impl Direction {
    pub(super) fn unit(self) -> i8 {
        match self {
            Self::Positive => 1,
            Self::Negative => -1,
        }
    }
}

/// The side is exactly limit + slope*h for all sufficiently small h > 0.
/// A zero slope proves constant side motion, even for a displaced limit.
#[derive(Clone)]
pub(super) struct SourceCertificate {
    pub(super) limit: Exact,
    pub(super) slope: i8,
    pub(super) present: bool,
}

pub(super) struct NaturalDirection<'g> {
    pub(super) point: ExactRuntime<'g>,
    pub(super) sides: BTreeMap<NodeId, SourceCertificate>,
}

impl NaturalRow<'_> {
    pub(super) fn prepare_direction(
        &self,
        axis: NodeId,
        direction: Direction,
        meter: &WorkMeter,
    ) -> Result<NaturalDirection<'_>, Failure> {
        let bindings = self.bindings;
        let varies = |node| if axis == node { direction.unit() } else { 0 };
        let (point, axis_limit, qualified, ordinary, order, se_active, wages) = (|| {
            self.validate(Some(axis), meter)?;
            let raw = self.prepare_raw(None, meter)?;
            let axis_limit = self.source(&raw, axis, meter)?;
            let (qualified, ordinary, order) = self.dividend_comparison(&raw, meter)?;
            let se_active = self.se_wage_carrier_active(&raw, meter)?;
            let wages = self.source(&raw, bindings.wages, meter)?;
            if let Some(state) = self.state {
                let mut targets = HashSet::new();
                for carrier in &state.carriers {
                    let target = carrier.target;
                    meter.charge(1).ok_or(EvalError::ResourceLimit(target))?;
                    if !targets.insert(target)
                        || raw.contains_key(&target)
                        || self.graph.data.writable_fact(target)?.is_none()
                    {
                        return Err(Failure::Invalid("invalid_config", Some(target)));
                    }
                }
            }
            let point = self.finish_prepare(raw, None, meter)?;
            Ok::<_, Failure>((
                point, axis_limit, qualified, ordinary, order, se_active, wages,
            ))
        })()
        .map_err(|error| error.at_stage(ErrorStage::Prepare))?;
        check_point_require(&point, self.require, meter)?;

        let certificate = (|| {
            let mut certificate = NaturalDirection {
                point,
                sides: BTreeMap::new(),
            };
            if axis != bindings.ordinary_dividends {
                certificate.record(axis, axis_limit, direction.unit(), true, meter)?;
            }
            let selected = order.then_with(|| {
                varies(bindings.qualified_dividends).cmp(&varies(bindings.ordinary_dividends))
            });
            let (ordinary_limit, ordinary_slope) = if selected == Ordering::Greater {
                (qualified, varies(bindings.qualified_dividends))
            } else {
                (ordinary, varies(bindings.ordinary_dividends))
            };
            certificate.record(
                bindings.ordinary_dividends,
                ordinary_limit,
                ordinary_slope,
                axis == bindings.ordinary_dividends
                    || certificate
                        .point
                        .inputs
                        .contains_key(&bindings.ordinary_dividends)
                    || selected == Ordering::Greater,
                meter,
            )?;
            if self.status != FilingStatus::MarriedJoint
                && (se_active || axis == bindings.self_employment)
            {
                certificate.record(
                    bindings.se_wages,
                    wages,
                    varies(bindings.wages),
                    true,
                    meter,
                )?;
            }
            if let (Some(filer), None) = (bindings.filer_profit, bindings.spouse_profit) {
                let limit = certificate
                    .point
                    .inputs
                    .get(&filer)
                    .cloned()
                    .unwrap_or_else(Exact::zero);
                certificate.record(filer, limit, varies(bindings.self_employment), true, meter)?;
            }
            if let Some(federal) = self.federal {
                for &(source, target) in federal.copy_routes() {
                    meter.charge(1).ok_or(EvalError::ResourceLimit(target))?;
                    if let Some(side) = certificate.side(source, target, meter)? {
                        certificate.record(target, side.limit, side.slope, side.present, meter)?;
                    }
                }
            }
            if let Some(state) = self.state {
                for carrier in &state.carriers {
                    certificate.state_side(carrier, axis, meter)?;
                }
            }
            Ok::<_, Failure>(certificate)
        })()
        .map_err(|error| error.at_stage(ErrorStage::Directional))?;
        certificate.check_constant_require(self.require, meter)?;
        Ok(certificate)
    }
}

impl NaturalDirection<'_> {
    /// Retain the original point, side limit and side slope as distinct values.
    pub(super) fn query(
        self,
        outputs: &[NodeId],
        mode: DirectionalMode,
        meter: &WorkMeter,
    ) -> Result<Vec<DirectionalValue>, Failure> {
        let shape_error =
            || Failure::Invalid("resource_limit", None).at_stage(ErrorStage::Directional);
        meter
            .charge(self.sides.len() as u64)
            .ok_or_else(shape_error)?;
        let mut sides = Vec::with_capacity(self.sides.len());
        for (node, side) in self.sides {
            let site = Self::site(node, meter);
            let slope = candidate(f64::from(side.slope), site, meter)
                .map_err(|error| error.at_stage(ErrorStage::Directional))?;
            meter
                .charge_estimate(slope.bits().saturating_mul(2))
                .ok_or_else(|| Failure::from(site.limit()).at_stage(ErrorStage::Directional))?;
            let motion = match side.slope.cmp(&0) {
                Ordering::Less => Motion::Below,
                Ordering::Equal => Motion::Const,
                Ordering::Greater => Motion::Above,
            };
            sides.push((
                node,
                SourceSide {
                    limit: side.limit,
                    true_tangent: Some(slope.clone()),
                    motion,
                    affine: Some(slope.clone()),
                    planning_tangent: Some(slope),
                    side_present: side.present,
                },
            ));
        }
        directional::query_prepared_with_meter(
            &self.point,
            outputs,
            &PreparedDirection(sides),
            mode,
            false,
            false,
            meter,
        )
        .result
        .map_err(|error| match error {
            QueryError::ShapeResourceLimit => shape_error(),
            QueryError::Point(error) => Failure::from(error).at_stage(ErrorStage::Point),
            QueryError::Direction(error) => Failure::Direction(error),
        })
    }

    fn site(node: NodeId, meter: &WorkMeter) -> OperationSite<'_> {
        OperationSite {
            node,
            meter: Some(meter),
        }
    }

    fn side(
        &self,
        source: NodeId,
        target: NodeId,
        meter: &WorkMeter,
    ) -> Result<Option<SourceCertificate>, Failure> {
        let Some(side) = self.sides.get(&source) else {
            return Ok(None);
        };
        meter
            .charge_estimate(side.limit.bits())
            .ok_or(EvalError::ResourceLimit(target))?;
        Ok(Some(side.clone()))
    }

    fn record(
        &mut self,
        node: NodeId,
        limit: Exact,
        slope: i8,
        present: bool,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        let site = Self::site(node, meter);
        meter.charge(1).ok_or_else(|| site.limit())?;
        let graph = &self.point.graph.data;
        if present {
            graph.validate_set(node, &limit)?;
            if slope != 0
                && graph
                    .writable_fact(node)?
                    .is_some_and(|fact| fact.requires_integer())
            {
                let mut error = StructuredError::new(
                    ErrorKind::UnresolvedSide,
                    ErrorStage::Directional,
                    "Moving source cannot remain within a discrete fact domain.".into(),
                );
                error.node = Some(node);
                return Err(Failure::Structured(Box::new(error)));
            }
        }
        let point_present = self.point.inputs.contains_key(&node);
        if present == point_present && slope == 0 {
            let point = graph.source_value(&self.point.inputs, self.point.status, node)?;
            if point.eqv(&limit, site)? {
                return Ok(());
            }
        }
        if self
            .sides
            .insert(
                node,
                SourceCertificate {
                    limit,
                    slope,
                    present,
                },
            )
            .is_some()
        {
            return Err(Failure::Invalid("invalid_config", Some(node)));
        }
        Ok(())
    }

    fn state_side(
        &mut self,
        carrier: &Carrier,
        axis: NodeId,
        meter: &WorkMeter,
    ) -> Result<(), Failure> {
        let Carrier { source, target, .. } = *carrier;
        let site = Self::site(target, meter);
        meter.charge(1).ok_or_else(|| site.limit())?;
        let Some(side) = self.side(source, target, meter)? else {
            // The direct axis is represented unless preparation clamps it and
            // leaves both its source value and source presence unchanged.
            if axis == source && !self.point.inputs.contains_key(&target) {
                let limit = self.point.graph.data.source_value(
                    &self.point.inputs,
                    self.point.status,
                    source,
                )?;
                self.record(target, limit, 0, true, meter)?;
            }
            return Ok(());
        };
        let present = carrier.explicit(Some(axis))
            || side.slope != 0
            || !side.limit.eqv(&Exact::zero(), site)?;
        let limit = if present {
            side.limit
        } else {
            self.point
                .graph
                .data
                .source_value(&HashMap::new(), self.point.status, target)?
        };
        self.record(target, limit, side.slope, present, meter)
    }

    fn check_constant_require(&self, ids: &[&str], meter: &WorkMeter) -> Result<(), Failure> {
        let graph = &self.point.graph.data;
        'requested: for &id in ids {
            let charge = |work| {
                meter
                    .charge(work)
                    .ok_or_else(|| Failure::from(EvalError::InvariantResourceLimit(id.into())))
            };
            let mut selected = None;
            for rule in &graph.invariants {
                charge(1)?;
                if matches!(rule, Invariant::Require { id: name, .. } if name == id) {
                    selected = Some(rule);
                    break;
                }
            }
            let Some(Invariant::Require {
                statuses,
                when_present,
                when_true,
                predicates,
                ..
            }) = selected
            else {
                return Err(EvalError::UnknownInvariant(id.into()).into());
            };
            charge(statuses.len() as u64)?;
            if !statuses.contains(&self.point.status) {
                continue;
            }
            let unresolved = |node| {
                let mut error = StructuredError::new(
                    ErrorKind::UnresolvedSide,
                    ErrorStage::Directional,
                    "Require dependencies are not proven locally constant.".into(),
                );
                error.identifier = Some(id.into());
                error.node = Some(node);
                Failure::Structured(Box::new(error))
            };
            for &fact in when_present {
                charge(1)?;
                let present = self.point.inputs.contains_key(&fact);
                if self
                    .sides
                    .get(&fact)
                    .is_some_and(|side| side.present != present)
                {
                    return Err(unresolved(fact));
                }
                if !present {
                    continue 'requested;
                }
            }
            for &fact in when_true {
                charge(1)?;
                if self.sides.contains_key(&fact) {
                    return Err(unresolved(fact));
                }
                let value = graph.source_value(&self.point.inputs, self.point.status, fact)?;
                if value.safe_integer() != Some(1) {
                    continue 'requested;
                }
            }
            for predicate in predicates {
                charge(2)?;
                let mut pending = vec![&predicate.right, &predicate.left];
                while let Some(term) = pending.pop() {
                    charge(1)?;
                    match term {
                        IntegerExpr::Node { node } => {
                            // A computed operand is constant when no source in its
                            // dependency closure carries a side certificate: every
                            // other source keeps its point value along the direction.
                            let mut seen = HashSet::new();
                            let mut closure = vec![*node];
                            while let Some(current) = closure.pop() {
                                charge(1)?;
                                if !seen.insert(current) {
                                    continue;
                                }
                                if self.sides.contains_key(&current) {
                                    return Err(unresolved(*node));
                                }
                                let op = &graph
                                    .nodes
                                    .get(&current)
                                    .ok_or(EvalError::NodeNotFound(current))?
                                    .op;
                                if matches!(op, Op::Unimplemented { .. }) {
                                    return Err(unresolved(*node));
                                }
                                let dependencies = op.dependencies();
                                charge(dependencies.len() as u64)?;
                                closure.extend(dependencies);
                            }
                        }
                        IntegerExpr::Subtract { left, right } => {
                            charge(2)?;
                            pending.extend([right.as_ref(), left.as_ref()]);
                        }
                        IntegerExpr::Sum { terms } => {
                            charge(terms.len() as u64)?;
                            pending.extend(terms.iter().rev());
                        }
                        IntegerExpr::Integer { .. } => {}
                    }
                }
            }
        }
        Ok(())
    }
}

pub(super) fn check_point_require(
    point: &ExactRuntime<'_>,
    ids: &[&str],
    meter: &WorkMeter,
) -> Result<(), Failure> {
    let Some(&first) = ids.first() else {
        return Ok(());
    };
    let resource = || Failure::from(EvalError::InvariantResourceLimit(first.into()));
    meter
        .charge(point.inputs.len() as u64)
        .ok_or_else(resource)?;
    let mut inputs = HashMap::new();
    for (&node, amount) in &point.inputs {
        meter.charge_estimate(amount.bits()).ok_or_else(resource)?;
        inputs.insert(node, amount.clone());
    }
    Runtime::with_inputs(&point.graph.data, point.status, inputs, meter)
        .check_require(ids)
        .map_err(|error| Failure::from(error).at_stage(ErrorStage::Invariant))
}
