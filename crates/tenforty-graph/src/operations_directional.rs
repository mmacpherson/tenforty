//! The metered directional contract used by the private exact session.
use super::*;
use std::cmp::Ordering;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Motion {
    Const,
    Above,
    Below,
    Unknown,
}

impl Motion {
    pub(crate) fn label(self) -> &'static str {
        match self {
            Self::Const => "const",
            Self::Above => "above",
            Self::Below => "below",
            Self::Unknown => "unknown",
        }
    }

    fn reverse(self) -> Self {
        match self {
            Self::Above => Self::Below,
            Self::Below => Self::Above,
            other => other,
        }
    }

    fn sum(self, other: Self) -> Self {
        match (self, other) {
            (Self::Const, motion) | (motion, Self::Const) => motion,
            (left, right) if left == right => left,
            _ => Self::Unknown,
        }
    }

    fn product(self, other: Self) -> Self {
        match (self, other) {
            (Self::Above, Self::Above) | (Self::Below, Self::Below) => Self::Above,
            (Self::Above, Self::Below) | (Self::Below, Self::Above) => Self::Below,
            _ => Self::Unknown,
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct Germ<S> {
    pub limit: S,
    pub tangent: Option<S>,
    pub motion: Motion,
    pub affine: Option<S>,
    selected: Option<NodeId>,
}

fn sign<S: Scalar>(value: &S, site: OperationSite<'_>) -> Result<Ordering, EvalError> {
    Ok(value
        .compare(&S::zero(), site)?
        .expect("exact directional scalar is ordered"))
}

impl<S: Scalar> Germ<S> {
    pub(crate) fn prepared(
        limit: S,
        tangent: Option<S>,
        motion: Motion,
        affine: Option<S>,
    ) -> Self {
        Self {
            limit,
            tangent,
            motion,
            affine,
            selected: None,
        }
    }

    fn constant(limit: S) -> Self {
        Self {
            limit,
            tangent: Some(S::zero()),
            motion: Motion::Const,
            affine: Some(S::zero()),
            selected: None,
        }
    }

    fn shaped(
        limit: S,
        tangent: Option<S>,
        motion: Motion,
        affine: Option<S>,
        site: OperationSite<'_>,
    ) -> Result<Self, EvalError> {
        let motion = match tangent.as_ref().map(|d| sign(d, site)).transpose()? {
            Some(Ordering::Greater) => Motion::Above,
            Some(Ordering::Less) => Motion::Below,
            _ => motion,
        };
        if motion == Motion::Const {
            return Ok(Self::constant(limit));
        }
        Ok(Self {
            limit,
            tangent,
            motion,
            affine,
            selected: None,
        })
    }

    fn affine(limit: S, slope: S, site: OperationSite<'_>) -> Result<Self, EvalError> {
        if slope.eqv(&S::zero(), site)? {
            return Ok(Self::constant(limit));
        }
        Self::shaped(
            limit,
            Some(slope.clone()),
            Motion::Unknown,
            Some(slope),
            site,
        )
    }

    fn scaled(self, limit: S, factor: &S, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let motion = match sign(factor, site)? {
            Ordering::Equal => return Ok(Self::constant(limit)),
            Ordering::Less => self.motion.reverse(),
            Ordering::Greater => self.motion,
        };
        let scale = |value: Option<S>| value.map(|v| v.mul(factor, site)).transpose();
        Self::shaped(
            limit,
            scale(self.tangent)?,
            motion,
            scale(self.affine)?,
            site,
        )
    }

    fn through(self, selected: NodeId) -> Self {
        Self {
            selected: Some(selected),
            ..self
        }
    }
}

#[derive(Debug, thiserror::Error)]
pub(crate) enum DirectionError {
    #[error(transparent)]
    Evaluation(#[from] EvalError),
    #[error("Unresolved side at node {node}, operand {operand}")]
    UnresolvedSide { node: NodeId, operand: NodeId },
    #[error("Unresolved limit at node {node}, operand {operand}")]
    UnresolvedLimit { node: NodeId, operand: NodeId },
    #[error("Node {0} is not a directional source")]
    InvalidSeed(NodeId),
}

impl DirectionError {
    pub(crate) fn recoverable_probe(&self) -> bool {
        matches!(
            self,
            Self::Evaluation(EvalError::DivisionByZero(_))
                | Self::UnresolvedSide { .. }
                | Self::UnresolvedLimit { .. }
        )
    }
}

type DirectionResult<T> = Result<T, DirectionError>;

pub(crate) trait TrueResolver<S> {
    fn germ(&mut self, node: NodeId) -> DirectionResult<Germ<S>>;
    fn source(&mut self, node: NodeId) -> DirectionResult<(S, S)>;
    fn present(&self, fact: NodeId) -> bool;
}

pub(crate) trait PlanningResolver<S> {
    fn germ(&mut self, node: NodeId) -> DirectionResult<Germ<S>>;
    fn tangent(&mut self, node: NodeId) -> DirectionResult<Option<S>>;
    fn source_tangent(&mut self, node: NodeId) -> DirectionResult<S>;
    fn probe(
        &mut self,
        node: NodeId,
        limit: &S,
        site: OperationSite<'_>,
    ) -> DirectionResult<Option<S>>;
}

trait Certified<S: Scalar> {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        resolver: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>>;

    fn planning(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        true_germ: &Germ<S>,
        resolver: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>>;
}

pub(crate) fn true_germ<S: Scalar>(
    op: &Op<S>,
    site: OperationSite<'_>,
    context: Context<'_, impl Tables<S>>,
    resolver: &mut impl TrueResolver<S>,
) -> DirectionResult<Germ<S>> {
    dispatch!(Op, op, true_germ(site, context, resolver))
}

pub(crate) fn planning<S: Scalar>(
    op: &Op<S>,
    site: OperationSite<'_>,
    context: Context<'_, impl Tables<S>>,
    germ: &Germ<S>,
    resolver: &mut impl PlanningResolver<S>,
) -> DirectionResult<Option<S>> {
    dispatch!(Op, op, planning(site, context, germ, resolver))
}

impl<S: Scalar> Certified<S> for Source {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let (point, seed) = r.source(site.node)?;
        Ok(Germ::affine(point, seed, site)?)
    }

    fn planning(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        Ok(Some(r.source_tangent(site.node)?))
    }
}

impl<S: Scalar> Certified<S> for ReadState {
    fn true_germ(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        Ok(Germ::constant(presence_value(
            self.0.is_some_and(|id| r.present(id)),
        )))
    }

    fn planning(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        _: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        Ok(Some(S::zero()))
    }
}

impl<S: Scalar> Certified<S> for Literal<'_, S> {
    fn true_germ(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        Ok(Germ::constant(self.0.clone()))
    }

    fn planning(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        _: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        Ok(Some(S::zero()))
    }
}

// Reuse the algebraic value and directional formulas on already queried
// operands. This resolver never traverses the graph.
struct Operands<S, const N: usize>([(NodeId, Jet<S>); N]);

impl<S: Scalar, const N: usize> DirectionResolver<S> for Operands<S, N> {
    fn jet(&mut self, id: NodeId, _: Mode) -> Result<Jet<S>, EvalError> {
        self.0
            .iter()
            .find(|(node, _)| *node == id)
            .map(|(_, jet)| jet.clone())
            .ok_or(EvalError::NodeNotFound(id))
    }
    fn input(&mut self, id: NodeId) -> Result<S, EvalError> {
        self.jet(id, Mode::True).map(|(value, _)| value)
    }
    fn present(&self, _: NodeId) -> bool {
        unreachable!("derived operands do not inspect presence")
    }
}

impl<S: Scalar, const N: usize> ValueResolver<S> for Operands<S, N> {
    fn value(&mut self, id: NodeId) -> Result<S, EvalError> {
        DirectionResolver::input(self, id)
    }
    fn input(&mut self, _: NodeId) -> Result<S, EvalError> {
        unreachable!("cached operands are for derived operations")
    }
    fn present(&self, _: NodeId) -> bool {
        unreachable!("derived operands do not inspect presence")
    }
}

#[derive(Clone, Copy)]
enum Algebra {
    Sum,
    Difference,
    Product,
    Quotient,
}

fn binary_shape<S: Scalar>(
    kind: Algebra,
    nodes: (NodeId, NodeId),
    lhs: &Germ<S>,
    rhs: &Germ<S>,
    site: OperationSite<'_>,
) -> DirectionResult<(Motion, Option<S>)> {
    let (l, r) = (&lhs.limit, &rhs.limit);
    let result = match kind {
        Algebra::Sum | Algebra::Difference => {
            let subtract = matches!(kind, Algebra::Difference);
            let motion = lhs.motion.sum(if subtract {
                rhs.motion.reverse()
            } else {
                rhs.motion
            });
            let affine = match (&lhs.affine, &rhs.affine) {
                (Some(a), Some(b)) => Some(if subtract {
                    a.sub(b, site)?
                } else {
                    a.add(b, site)?
                }),
                _ => None,
            };
            (motion, affine)
        }
        Algebra::Product if lhs.motion == Motion::Const || rhs.motion == Motion::Const => {
            let (factor, other) = if lhs.motion == Motion::Const {
                (l, rhs)
            } else {
                (r, lhs)
            };
            let result = other.clone().scaled(S::zero(), factor, site)?;
            (result.motion, result.affine)
        }
        Algebra::Product if l.eqv(&S::zero(), site)? && r.eqv(&S::zero(), site)? => {
            (lhs.motion.product(rhs.motion), None)
        }
        Algebra::Quotient if nodes.0 == nodes.1 => (Motion::Const, Some(S::zero())),
        Algebra::Quotient if rhs.motion == Motion::Const => {
            let inverse = S::one().quotient(r, site)?;
            let result = lhs.clone().scaled(S::zero(), &inverse, site)?;
            (result.motion, result.affine)
        }
        _ => (Motion::Unknown, None),
    };
    Ok(result)
}

macro_rules! certified_binary {
    ($name:ident, $kind:ident) => {
        impl<S: Scalar> Certified<S> for $name {
            fn true_germ(
                self,
                site: OperationSite<'_>,
                context: Context<'_, impl Tables<S>>,
                resolver: &mut impl TrueResolver<S>,
            ) -> DirectionResult<Germ<S>> {
                let (l, r) = (self.0, self.1);
                let lhs = resolver.germ(l)?;
                let rhs = resolver.germ(r)?;
                let kind = Algebra::$kind;
                if matches!(kind, Algebra::Difference) && l == r {
                    return Ok(Germ::constant(S::zero()));
                }
                if matches!(kind, Algebra::Quotient) && rhs.limit.eqv(&S::zero(), site)? {
                    return match rhs.motion {
                        Motion::Const => Err(EvalError::DivisionByZero(site.node).into()),
                        Motion::Above | Motion::Below if l == r => Ok(Germ::constant(S::one())),
                        _ => Err(DirectionError::UnresolvedLimit {
                            node: site.node,
                            operand: r,
                        }),
                    };
                }
                let (motion, affine) = binary_shape(kind, (l, r), &lhs, &rhs, site)?;
                let limit_pair = || {
                    Operands([
                        (l, (lhs.limit.clone(), Tangent(S::zero()))),
                        (r, (rhs.limit.clone(), Tangent(S::zero()))),
                    ])
                };
                if let Some(slope) = affine {
                    let limit = self.value(site, context, &mut limit_pair())?;
                    return Ok(Germ::affine(limit, slope, site)?);
                }
                let (limit, tangent) = match (lhs.tangent.clone(), rhs.tangent.clone()) {
                    (Some(dl), Some(dr)) => {
                        let mut operands = Operands([
                            (l, (lhs.limit, Tangent(dl))),
                            (r, (rhs.limit, Tangent(dr))),
                        ]);
                        let (limit, Tangent(derivative)) =
                            self.direction(site, context, Mode::True, &mut operands)?;
                        (limit, Some(derivative))
                    }
                    _ => (self.value(site, context, &mut limit_pair())?, None),
                };
                Ok(Germ::shaped(limit, tangent, motion, None, site)?)
            }

            fn planning(
                self,
                site: OperationSite<'_>,
                context: Context<'_, impl Tables<S>>,
                _: &Germ<S>,
                resolver: &mut impl PlanningResolver<S>,
            ) -> DirectionResult<Option<S>> {
                let (l, r) = (self.0, self.1);
                // A successful true quotient with a zero denominator limit
                // is the certified removable same-operand case.
                let lhs = resolver.germ(l)?;
                let rhs = resolver.germ(r)?;
                if l == r && matches!(Algebra::$kind, Algebra::Difference | Algebra::Quotient) {
                    return Ok(Some(S::zero()));
                }
                let (Some(dl), Some(dr)) = (resolver.tangent(l)?, resolver.tangent(r)?) else {
                    return Ok(None);
                };
                let mut operands =
                    Operands([(l, (lhs.limit, Tangent(dl))), (r, (rhs.limit, Tangent(dr)))]);
                let (_, Tangent(tangent)) =
                    self.direction(site, context, Mode::Planning, &mut operands)?;
                Ok(Some(tangent))
            }
        }
    };
}

certified_binary!(Add, Sum);
certified_binary!(Sub, Difference);
certified_binary!(Mul, Product);
certified_binary!(Div, Quotient);

impl<S: Scalar> Certified<S> for Neg {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let germ = r.germ(self.0)?;
        let limit = germ.limit.neg(site)?;
        Ok(germ.scaled(limit, &S::one().neg(site)?, site)?)
    }

    fn planning(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        Ok(r.tangent(self.0)?.map(|t| t.neg(site)).transpose()?)
    }
}

impl<S: Scalar> Certified<S> for Status<'_> {
    fn true_germ(
        self,
        _: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let selected = *self.0.get(context.status);
        Ok(r.germ(selected)?.through(selected))
    }

    fn planning(
        self,
        _: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        r.tangent(*self.0.get(context.status))
    }
}

impl IfPositive {
    fn true_arm<S: Scalar>(
        &self,
        guard: &Germ<S>,
        site: OperationSite<'_>,
    ) -> DirectionResult<NodeId> {
        Ok(match sign(&guard.limit, site)? {
            Ordering::Greater => self.then,
            Ordering::Less => self.otherwise,
            Ordering::Equal => match guard.motion {
                Motion::Above => self.then,
                Motion::Below | Motion::Const => self.otherwise,
                Motion::Unknown => {
                    return Err(DirectionError::UnresolvedSide {
                        node: site.node,
                        operand: self.condition,
                    })
                }
            },
        })
    }

    fn planning_guard(&self, selected: NodeId) -> Option<NodeId> {
        (selected == self.otherwise && self.then != self.otherwise).then_some(self.condition)
    }

    fn probe_guard<S: Scalar>(guard: &Germ<S>, site: OperationSite<'_>) -> DirectionResult<bool> {
        Ok(guard.motion == Motion::Const && guard.limit.eqv(&S::zero(), site)?)
    }

    fn probe_candidate<S: Scalar>(
        &self,
        motion: Option<S>,
        site: OperationSite<'_>,
    ) -> DirectionResult<Option<NodeId>> {
        match motion {
            Some(motion) if motion.gt(&S::zero(), site)? => Ok(Some(self.then)),
            _ => Ok(None),
        }
    }
}

impl<S: Scalar> Certified<S> for IfPositive {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let guard = r.germ(self.condition)?;
        let selected = self.true_arm(&guard, site)?;
        Ok(r.germ(selected)?.through(selected))
    }

    fn planning(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        germ: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        let selected = germ.selected.expect("certified conditional arm");
        let legal = r.tangent(selected)?;
        if let Some(guard_node) = self.planning_guard(selected) {
            let guard = r.germ(guard_node)?;
            if Self::probe_guard(&guard, site)? {
                if let Some(candidate) = self.probe_candidate(r.tangent(guard_node)?, site)? {
                    if let Some(tangent) = r.probe(candidate, &germ.limit, site)? {
                        return Ok(Some(tangent));
                    }
                }
            }
        }
        Ok(legal)
    }
}

fn select_band<S: Scalar>(
    position: &S,
    motion: Motion,
    arg: NodeId,
    site: OperationSite<'_>,
) -> DirectionResult<S> {
    let floor = position.floor(site)?;
    if !position.eqv(&floor, site)? {
        return Ok(floor);
    }
    match motion {
        Motion::Below => Ok(floor.sub(&S::one(), site)?),
        Motion::Above | Motion::Const => Ok(floor),
        Motion::Unknown => Err(DirectionError::UnresolvedSide {
            node: site.node,
            operand: arg,
        }),
    }
}

impl<S: Scalar> Certified<S> for Floor {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let input = r.germ(self.0)?;
        Ok(Germ::constant(select_band(
            &input.limit,
            input.motion,
            self.0,
            site,
        )?))
    }
    fn planning(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        _: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        Ok(Some(S::zero()))
    }
}

impl<S: Scalar> Certified<S> for Quantize<'_, S> {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let input = r.germ(self.arg)?;
        let position = self.position(site, &input.limit)?;
        let band = select_band(&position, input.motion, self.arg, site)?;
        Ok(Germ::constant(self.band_value(site, &band)?))
    }
    fn planning(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        r.tangent(self.arg)
    }
}

impl<const MAX: bool> Extremum<MAX> {
    fn planning_arm<S: Scalar>(
        &self,
        left: &Germ<S>,
        right: &Germ<S>,
        site: OperationSite<'_>,
    ) -> DirectionResult<Option<NodeId>> {
        if self.0 == self.1 || !left.limit.eqv(&right.limit, site)? {
            let selected = if Self::choose_left(&left.limit, &right.limit, site)? {
                self.0
            } else {
                self.1
            };
            Ok(Some(selected))
        } else {
            Ok(None)
        }
    }

    fn planning_tie<S: Scalar>(
        left: Option<S>,
        right: Option<S>,
        site: OperationSite<'_>,
    ) -> DirectionResult<Option<S>> {
        let (Some(left), Some(right)) = (left, right) else {
            return Ok(None);
        };
        Ok(Some(if Self::choose_left(&left, &right, site)? {
            left
        } else {
            right
        }))
    }
}

impl<S: Scalar, const MAX: bool> Certified<S> for Extremum<MAX> {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let left = r.germ(self.0)?;
        let right = r.germ(self.1)?;
        if self.0 == self.1 || !left.limit.eqv(&right.limit, site)? {
            return Ok(if Self::choose_left(&left.limit, &right.limit, site)? {
                left
            } else {
                right
            });
        }
        let tangent = match (&left.tangent, &right.tangent) {
            (Some(a), Some(b)) => {
                if !a.eqv(b, site)? {
                    return Ok(if Self::choose_left(a, b, site)? {
                        left
                    } else {
                        right
                    });
                }
                Some(a.clone())
            }
            _ => None,
        };
        if let (Some(a), Some(b)) = (&left.affine, &right.affine) {
            if a.eqv(b, site)? {
                return Ok(left);
            }
        }
        let motion = if left.motion == right.motion {
            left.motion
        } else {
            Motion::Unknown
        };
        Ok(Germ::shaped(left.limit, tangent, motion, None, site)?)
    }

    fn planning(
        self,
        site: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        let left = r.germ(self.0)?;
        let right = r.germ(self.1)?;
        if let Some(selected) = self.planning_arm(&left, &right, site)? {
            return r.tangent(selected);
        }
        Self::planning_tie(r.tangent(self.0)?, r.tangent(self.1)?, site)
    }
}

fn continuous_unknown<S: Scalar>(
    limit: S,
    input: &Germ<S>,
    site: OperationSite<'_>,
) -> Result<Germ<S>, EvalError> {
    let tangent = match &input.tangent {
        Some(tangent) if tangent.eqv(&S::zero(), site)? => Some(S::zero()),
        _ => None,
    };
    Germ::shaped(limit, tangent, Motion::Unknown, None, site)
}

fn bracket_true<S: Scalar>(
    operand: NodeId,
    income: Germ<S>,
    brackets: &[impl BracketView<S>],
    site: OperationSite<'_>,
) -> DirectionResult<Germ<S>> {
    let origin = sign(&income.limit, site)?;
    if origin == Ordering::Less {
        return Ok(Germ::constant(S::zero()));
    }
    let limit = match income.motion {
        Motion::Above => positive_income_tax(site, brackets, &income.limit, false)?,
        Motion::Unknown => {
            let ordinary = progressive_tax(site, brackets, &income.limit)?;
            let above = positive_income_tax(site, brackets, &income.limit, false)?;
            if !ordinary.eqv(&above, site)? {
                return Err(DirectionError::UnresolvedSide {
                    node: site.node,
                    operand,
                });
            }
            ordinary
        }
        Motion::Const | Motion::Below => progressive_tax(site, brackets, &income.limit)?,
    };
    let rate = match income.motion {
        Motion::Const => return Ok(Germ::constant(limit)),
        Motion::Above => bracket_rate(site, brackets, &income.limit, Some(&S::one()))?,
        Motion::Below => bracket_rate(site, brackets, &income.limit, None)?,
        Motion::Unknown => {
            let lower = bracket_rate(site, brackets, &income.limit, None)?;
            let upper = bracket_rate(site, brackets, &income.limit, Some(&S::one()))?;
            if !lower.eqv(&upper, site)? {
                return Ok(continuous_unknown(limit, &income, site)?);
            }
            lower
        }
    };
    Ok(income.scaled(limit, &rate, site)?)
}

fn bracket_planning<S: Scalar>(
    income: Germ<S>,
    motion: Option<S>,
    brackets: &[impl BracketView<S>],
    site: OperationSite<'_>,
) -> DirectionResult<Option<S>> {
    let Some(motion) = motion else {
        return Ok(None);
    };
    let rate = bracket_rate(site, brackets, &income.limit, Some(&motion))?;
    Ok(Some(rate.mul(&motion, site)?))
}

impl<S: Scalar> Certified<S> for BracketTax<'_> {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let brackets = bracket_rows(&context, self.0)?;
        bracket_true(self.1, r.germ(self.1)?, brackets, site)
    }

    fn planning(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        let brackets = bracket_rows(&context, self.0)?;
        bracket_planning(r.germ(self.1)?, r.tangent(self.1)?, brackets, site)
    }
}

impl<S: Scalar> Certified<S> for PhaseOut<'_, S> {
    fn true_germ(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        r: &mut impl TrueResolver<S>,
    ) -> DirectionResult<Germ<S>> {
        let income = r.germ(self.agi)?;
        let threshold = self.threshold.get(context.status);
        if income.limit.lt(threshold, site)?
            || (income.limit.eqv(threshold, site)?
                && matches!(income.motion, Motion::Below | Motion::Const))
        {
            return Ok(Germ::constant(self.base.clone()));
        }
        if income.limit.eqv(threshold, site)? && income.motion == Motion::Unknown {
            if self.rate.eqv(&S::zero(), site)? {
                return Ok(Germ::constant(self.base.clone()));
            }
            return Ok(continuous_unknown(self.base.clone(), &income, site)?);
        }
        let remaining = self
            .base
            .sub(&reduction(site, threshold, self.rate, &income.limit)?, site)?;
        if remaining.lt(&S::zero(), site)? {
            return Ok(Germ::constant(S::zero()));
        }
        let germ = income.scaled(remaining, &self.rate.neg(site)?, site)?;
        if germ.limit.gt(&S::zero(), site)? || germ.motion == Motion::Above {
            return Ok(germ);
        }
        if matches!(germ.motion, Motion::Const | Motion::Below) {
            return Ok(Germ::constant(S::zero()));
        }
        Ok(continuous_unknown(S::zero(), &germ, site)?)
    }

    fn planning(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        _: &Germ<S>,
        r: &mut impl PlanningResolver<S>,
    ) -> DirectionResult<Option<S>> {
        let income = r.germ(self.agi)?;
        let Some(tangent) = r.tangent(self.agi)? else {
            return Ok(None);
        };
        let mut operands = Operands([(self.agi, (income.limit, Tangent(tangent)))]);
        let (_, Tangent(planning)) =
            self.direction(site, context, Mode::Planning, &mut operands)?;
        Ok(Some(planning))
    }
}

#[path = "operations_directional_continuation.rs"]
pub(crate) mod continuation;
