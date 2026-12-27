use crate::eval::EvalError;
use crate::exact_limits::OperationSite;
use crate::graph::{
    Bracket, ByStatus, FilingStatus, Graph, NodeId, Op, TableId, TaxTableQuantizeMode,
};
use crate::operation_math::{divide, Scalar};

pub(crate) type Value<S = f64> = S;
#[derive(Clone, Debug)]
pub(crate) struct Partial<S = f64>(S);

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Tangent<S = f64>(pub S);
pub(crate) type Jet<V = f64, T = V> = (Value<V>, Tangent<T>);

pub(crate) trait ValueResolver<S = f64> {
    fn value(&mut self, id: NodeId) -> Result<Value<S>, EvalError>;
    fn input(&mut self, id: NodeId) -> Result<Value<S>, EvalError>;
    fn present(&self, id: NodeId) -> bool;
}

pub(crate) trait DirectionResolver<S = f64> {
    fn jet(&mut self, id: NodeId, mode: Mode) -> Result<Jet<S>, EvalError>;
    fn input(&mut self, id: NodeId) -> Result<Value<S>, EvalError>;
    fn present(&self, id: NodeId) -> bool;
    // A trace resolver observes the actual decision, including planning probes.
    // The normal resolver has no observer state or runtime switch.
    fn selected(&mut self, _arm: NodeId) {}
    fn probe(&mut self, id: NodeId, mode: Mode) -> Result<Jet<S>, EvalError> {
        self.jet(id, mode)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum Mode {
    True,
    Planning,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Boundary {
    Smooth,
    ContinuousTie,
    Jump,
    Deferred(NodeId),
}

/// An ordered, unevaluated local partial. Keeping the quotient's operands
/// preserves the legacy reverse arithmetic with adjoints other than one.
#[derive(Clone, Debug)]
pub(crate) enum LocalPartial<V = f64, P = V> {
    Unit,
    NegativeUnit,
    Zero,
    Scale(Partial<P>),
    Reciprocal(Value<V>),
    NegativeQuotient(Value<V>, Value<V>),
}

impl<S: Scalar> LocalPartial<S> {
    pub(crate) fn accumulate(self, node: NodeId, adjoint: &S, current: &S) -> Result<S, EvalError> {
        self.accumulate_at(OperationSite::unmetered(node), adjoint, current)
    }

    pub(crate) fn accumulate_at(
        self,
        node: OperationSite<'_>,
        adjoint: &S,
        current: &S,
    ) -> Result<S, EvalError> {
        match self {
            Self::Unit => current.add(adjoint, node),
            Self::NegativeUnit => current.sub(adjoint, node),
            Self::Zero => current.add(&S::zero(), node),
            Self::Scale(rate) => current.add(&adjoint.mul(&rate.0, node)?, node),
            Self::Reciprocal(right) => current.add(&adjoint.quotient(&right, node)?, node),
            Self::NegativeQuotient(left, right) => {
                let contribution = adjoint
                    .mul(&left, node)?
                    .quotient(&right.mul(&right, node)?, node)?;
                current.sub(&contribution, node)
            }
        }
    }
}

pub(crate) trait BracketView<S> {
    fn threshold(&self) -> Option<&S>;
    fn rate(&self) -> &S;
}

impl BracketView<f64> for Bracket {
    fn threshold(&self) -> Option<&f64> {
        Some(&self.threshold)
    }
    fn rate(&self) -> &f64 {
        &self.rate
    }
}

pub(crate) trait Tables<S> {
    type Bracket: BracketView<S>;
    fn brackets(&self, status: FilingStatus, table: &TableId) -> Option<&[Self::Bracket]>;
}

impl Tables<f64> for Graph {
    type Bracket = Bracket;
    fn brackets(&self, status: FilingStatus, table: &TableId) -> Option<&[Bracket]> {
        self.tables
            .get(table)
            .map(|table| table.brackets.get(status).as_slice())
    }
}

pub(crate) struct Context<'g, G = Graph> {
    pub graph: &'g G,
    pub status: FilingStatus,
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
pub(crate) enum PointStart<'g, S, B> {
    Input,
    Present(NodeId),
    Immediate(S),
    Unary(NodeId),
    Binary(NodeId, NodeId),
    Forward(NodeId),
    Select(IfPositive),
    BracketIncome(NodeId, &'g [B]),
}

trait Definition<S: Scalar> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        context: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError>;

    fn value(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<Value<S>, EvalError>;

    fn partials(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mode: Mode,
        value: impl FnMut(NodeId) -> Value<S>,
        emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError>;

    fn boundary(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        value: impl FnMut(NodeId) -> Value<S>,
    ) -> Result<Boundary, EvalError>;

    fn direction(
        self,
        site: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError>;
}

macro_rules! dispatch {
    ($variant:ident, $op:expr, $method:ident($($args:expr),*)) => {
        match $op {
            $variant::Input | $variant::Fact { .. } => Source.$method($($args),*),
            $variant::Unimplemented { .. } => ReadState(None).$method($($args),*),
            $variant::Present { fact } => ReadState(Some(*fact)).$method($($args),*),
            $variant::Import { .. } => Source.$method($($args),*),
            $variant::Literal { value } => Literal(value).$method($($args),*),
            $variant::Add { left, right } => Add(*left, *right).$method($($args),*),
            $variant::Sub { left, right } => Sub(*left, *right).$method($($args),*),
            $variant::Mul { left, right } => Mul(*left, *right).$method($($args),*),
            $variant::Div { left, right } => Div(*left, *right).$method($($args),*),
            $variant::Max { left, right } => Extremum::<true>(*left, *right).$method($($args),*),
            $variant::Min { left, right } => Extremum::<false>(*left, *right).$method($($args),*),
            $variant::Neg { arg } => Neg(*arg).$method($($args),*),
            $variant::Floor { arg } => Floor(*arg).$method($($args),*),
            $variant::TaxTableQuantize { arg, step, output_offset, mode } =>
                Quantize { arg: *arg, step, offset: output_offset, mode: *mode }.$method($($args),*),
            $variant::BracketTax { table, income } => BracketTax(table, *income).$method($($args),*),
            $variant::PhaseOut { base, threshold, rate, agi } =>
                PhaseOut { base, threshold, rate, agi: *agi }.$method($($args),*),
            $variant::ByStatus { values } => Status(values).$method($($args),*),
            $variant::IfPositive { cond, then, otherwise } =>
                IfPositive { condition: *cond, then: *then, otherwise: *otherwise }.$method($($args),*),
        }
    };
}

#[cfg(test)]
pub(crate) fn value(
    op: &Op,
    id: NodeId,
    context: Context<'_>,
    resolver: &mut impl ValueResolver,
) -> Result<Value, EvalError> {
    op.validate(id)?;
    value_typed(op, OperationSite::unmetered(id), context, resolver)
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
pub(crate) fn point_start<'g, S: Scalar, G: Tables<S>>(
    op: &Op<S>,
    context: Context<'g, G>,
) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
    dispatch!(Op, op, point_start(context))
}

pub(crate) fn value_typed<S: Scalar>(
    op: &Op<S>,
    site: OperationSite<'_>,
    context: Context<'_, impl Tables<S>>,
    resolver: &mut impl ValueResolver<S>,
) -> Result<S, EvalError> {
    dispatch!(Op, op, value(site, context, resolver))
}

pub(crate) fn partials(
    op: &Op,
    id: NodeId,
    context: Context<'_>,
    mode: Mode,
    value: impl FnMut(NodeId) -> Value,
    mut emit: impl FnMut(NodeId, LocalPartial) -> Result<(), EvalError>,
) -> Result<(), EvalError> {
    dispatch!(
        Op,
        op,
        partials(
            OperationSite::unmetered(id),
            context,
            mode,
            value,
            |id, partial| {
                #[cfg(test)]
                count_derivative_record();
                emit(id, partial)
            }
        )
    )
}

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
pub(crate) fn partials_typed<S: Scalar>(
    op: &Op<S>,
    site: OperationSite<'_>,
    context: Context<'_, impl Tables<S>>,
    value: impl FnMut(NodeId) -> S,
    emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
) -> Result<(), EvalError> {
    dispatch!(Op, op, partials(site, context, Mode::True, value, emit))
}

pub(crate) fn boundary(
    op: &Op,
    id: NodeId,
    context: Context<'_>,
    value: impl FnMut(NodeId) -> Value,
) -> Result<Boundary, EvalError> {
    dispatch!(
        Op,
        op,
        boundary(OperationSite::unmetered(id), context, value)
    )
}

pub(crate) fn direction(
    op: &Op,
    id: NodeId,
    context: Context<'_>,
    mode: Mode,
    resolver: &mut impl DirectionResolver,
) -> Result<Jet, EvalError> {
    dispatch!(
        Op,
        op,
        direction(OperationSite::unmetered(id), context, mode, resolver)
    )
}

#[cfg(any(test, feature = "python"))]
pub(crate) fn trace_direction<S: Scalar>(
    op: &Op<S>,
    site: OperationSite<'_>,
    context: Context<'_, impl Tables<S>>,
    mode: Mode,
    resolver: &mut impl DirectionResolver<S>,
) -> Result<Jet<S>, EvalError> {
    dispatch!(Op, op, direction(site, context, mode, resolver))
}

use Boundary::{ContinuousTie, Deferred, Jump, Smooth};
use LocalPartial::{NegativeQuotient, NegativeUnit, Reciprocal, Scale, Unit, Zero};

struct Source;

impl<S: Scalar> Definition<S> for Source {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Input)
    }

    fn value(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<Value<S>, EvalError> {
        resolver.input(id.node)
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        _: impl FnMut(NodeId) -> Value<S>,
        _: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        Ok(())
    }

    fn boundary(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: impl FnMut(NodeId) -> Value<S>,
    ) -> Result<Boundary, EvalError> {
        Ok(Smooth)
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        Ok((resolver.input(id.node)?, Tangent(S::zero())))
    }
}

struct ReadState(Option<NodeId>);

pub(crate) fn presence_value<S: Scalar>(present: bool) -> S {
    if present {
        S::one()
    } else {
        S::zero()
    }
}

impl<S: Scalar> Definition<S> for ReadState {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(self
            .0
            .map_or_else(|| PointStart::Immediate(S::zero()), PointStart::Present))
    }

    fn value(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<Value<S>, EvalError> {
        Ok(presence_value(
            self.0.is_some_and(|id| resolver.present(id)),
        ))
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        _: impl FnMut(NodeId) -> Value<S>,
        _: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        Ok(())
    }

    fn boundary(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: impl FnMut(NodeId) -> Value<S>,
    ) -> Result<Boundary, EvalError> {
        Ok(Smooth)
    }

    fn direction(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        Ok((
            presence_value(self.0.is_some_and(|id| resolver.present(id))),
            Tangent(S::zero()),
        ))
    }
}

struct Literal<'a, S>(&'a S);

impl<S: Scalar> Definition<S> for Literal<'_, S> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Immediate(self.0.clone()))
    }

    fn value(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: &mut impl ValueResolver<S>,
    ) -> Result<Value<S>, EvalError> {
        Ok(self.0.clone())
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        _: impl FnMut(NodeId) -> Value<S>,
        _: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        Ok(())
    }

    fn boundary(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: impl FnMut(NodeId) -> Value<S>,
    ) -> Result<Boundary, EvalError> {
        Ok(Smooth)
    }

    fn direction(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        _: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        Ok((self.0.clone(), Tangent(S::zero())))
    }
}

/// Algebraic operations are smooth on their value domain and share true and
/// planning derivative rules. The closures describe one operation each.
macro_rules! binary {
    ($name:ident, $scalar:ident, $value:expr, $partials:expr, $direction:expr) => {
        struct $name(NodeId, NodeId);

        impl<$scalar: Scalar> Definition<$scalar> for $name {
            #[cfg(any(
                test,
                feature = "python",
                feature = "wasm",
                all(target_arch = "wasm32", feature = "exact-runtime-qa")
            ))]
            fn point_start<'g, G: Tables<$scalar>>(
                self,
                _: Context<'g, G>,
            ) -> Result<PointStart<'g, $scalar, G::Bracket>, EvalError> {
                Ok(PointStart::Binary(self.0, self.1))
            }

            fn value(
                self,
                id: OperationSite<'_>,
                _: Context<'_, impl Tables<$scalar>>,
                resolver: &mut impl ValueResolver<$scalar>,
            ) -> Result<Value<$scalar>, EvalError> {
                let left = resolver.value(self.0)?;
                let right = resolver.value(self.1)?;
                ($value)(id, left, right)
            }

            fn partials(
                self,
                id: OperationSite<'_>,
                _: Context<'_, impl Tables<$scalar>>,
                _: Mode,
                mut value: impl FnMut(NodeId) -> Value<$scalar>,
                mut emit: impl FnMut(NodeId, LocalPartial<$scalar>) -> Result<(), EvalError>,
            ) -> Result<(), EvalError> {
                let (left, right) = (self.0, self.1);
                if let Some((first, second)) = ($partials)(id, (left, right), &mut value)? {
                    emit(left, first)?;
                    emit(right, second)?;
                }
                Ok(())
            }

            fn boundary(
                self,
                _: OperationSite<'_>,
                _: Context<'_, impl Tables<$scalar>>,
                _: impl FnMut(NodeId) -> Value<$scalar>,
            ) -> Result<Boundary, EvalError> {
                Ok(Smooth)
            }

            fn direction(
                self,
                id: OperationSite<'_>,
                _: Context<'_, impl Tables<$scalar>>,
                mode: Mode,
                resolver: &mut impl DirectionResolver<$scalar>,
            ) -> Result<Jet<$scalar>, EvalError> {
                let left = resolver.jet(self.0, mode)?;
                let right = resolver.jet(self.1, mode)?;
                ($direction)(id, left, right)
            }
        }
    };
}

binary!(
    Add,
    S,
    |id, left: S, right| left.add(&right, id),
    |_, _, _| Ok::<_, EvalError>(Some((Unit, Unit))),
    |id, (l, Tangent(dl)): Jet<S>, (r, Tangent(dr))| Ok((
        l.add(&r, id)?,
        Tangent(dl.add(&dr, id)?)
    ))
);

binary!(
    Sub,
    S,
    |id, left: S, right| left.sub(&right, id),
    |_, _, _| Ok::<_, EvalError>(Some((Unit, NegativeUnit))),
    |id, (l, Tangent(dl)): Jet<S>, (r, Tangent(dr))| Ok((
        l.sub(&r, id)?,
        Tangent(dl.sub(&dr, id)?)
    ))
);

binary!(
    Mul,
    S,
    |id, left: S, right| left.mul(&right, id),
    |_, (left, right), value: &mut dyn FnMut(NodeId) -> S| {
        let left = value(left);
        let right = value(right);
        Ok::<_, EvalError>(Some((Scale(Partial(right)), Scale(Partial(left)))))
    },
    |id, (l, Tangent(dl)): Jet<S>, (r, Tangent(dr))| Ok((
        l.mul(&r, id)?,
        Tangent(dl.mul(&r, id)?.add(&l.mul(&dr, id)?, id)?)
    ))
);

binary!(
    Div,
    S,
    |id, left: S, right| divide(id, &left, &right),
    |id, (left, right), value: &mut dyn FnMut(NodeId) -> S| {
        let left = value(left);
        let right = value(right);
        Ok::<_, EvalError>(
            (!right.eqv(&S::zero(), id)?)
                .then(|| (Reciprocal(right.clone()), NegativeQuotient(left, right))),
        )
    },
    |id, (l, Tangent(dl)): Jet<S>, (r, Tangent(dr))| Ok((
        divide(id, &l, &r)?,
        Tangent(
            dl.mul(&r, id)?
                .sub(&l.mul(&dr, id)?, id)?
                .quotient(&r.mul(&r, id)?, id)?
        )
    ))
);

#[derive(Clone, Copy)]
struct Extremum<const MAX: bool>(NodeId, NodeId);

impl<const MAX: bool> Extremum<MAX> {
    fn choose_left<S: Scalar>(
        left: &S,
        right: &S,
        id: OperationSite<'_>,
    ) -> Result<bool, EvalError> {
        if MAX {
            left.ge(right, id)
        } else {
            left.le(right, id)
        }
    }
}

impl<S: Scalar, const MAX: bool> Definition<S> for Extremum<MAX> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Binary(self.0, self.1))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<Value<S>, EvalError> {
        let left = resolver.value(self.0)?;
        let right = resolver.value(self.1)?;
        if MAX {
            left.max_value(&right, id)
        } else {
            left.min_value(&right, id)
        }
    }

    fn partials(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        mut value: impl FnMut(NodeId) -> Value<S>,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        let left = value(self.0);
        let right = value(self.1);
        emit(
            if Self::choose_left(&left, &right, id)? {
                self.0
            } else {
                self.1
            },
            Unit,
        )?;
        Ok(())
    }

    fn boundary(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mut value: impl FnMut(NodeId) -> Value<S>,
    ) -> Result<Boundary, EvalError> {
        Ok(if value(self.0).eqv(&value(self.1), id)? {
            ContinuousTie
        } else {
            Smooth
        })
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let left = resolver.jet(self.0, mode)?;
        let right = resolver.jet(self.1, mode)?;
        let (left_value, Tangent(left_tangent)) = &left;
        let (right_value, Tangent(right_tangent)) = &right;
        let choose_left = if left_value.eqv(right_value, id)? {
            Self::choose_left(left_tangent, right_tangent, id)?
        } else {
            Self::choose_left(left_value, right_value, id)?
        };
        resolver.selected(if choose_left { self.0 } else { self.1 });
        Ok(if choose_left { left } else { right })
    }
}

struct Neg(NodeId);

impl<S: Scalar> Definition<S> for Neg {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Unary(self.0))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<Value<S>, EvalError> {
        resolver.value(self.0)?.neg(id)
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        _: impl FnMut(NodeId) -> Value<S>,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        emit(self.0, NegativeUnit)?;
        Ok(())
    }

    fn boundary(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: impl FnMut(NodeId) -> Value<S>,
    ) -> Result<Boundary, EvalError> {
        Ok(Smooth)
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let (value, Tangent(tangent)) = resolver.jet(self.0, mode)?;
        Ok((value.neg(id)?, Tangent(tangent.neg(id)?)))
    }
}

fn lower_band<S: Scalar>(
    id: OperationSite<'_>,
    position: &S,
    true_motion: &S,
) -> Result<S, EvalError> {
    let band = position.floor(id)?;
    if position.eqv(&band, id)? && true_motion.lt(&S::zero(), id)? {
        band.sub(&S::one(), id)
    } else {
        Ok(band)
    }
}

fn band_boundary<S: Scalar>(id: OperationSite<'_>, position: &S) -> Result<Boundary, EvalError> {
    Ok(
        if position.is_finite() && position.eqv(&position.floor(id)?, id)? {
            Jump
        } else {
            Smooth
        },
    )
}

struct Floor(NodeId);

impl<S: Scalar> Definition<S> for Floor {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Unary(self.0))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<S, EvalError> {
        resolver.value(self.0)?.floor(id)
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        _: impl FnMut(NodeId) -> S,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        emit(self.0, Zero)?;
        Ok(())
    }

    fn boundary(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mut value: impl FnMut(NodeId) -> S,
    ) -> Result<Boundary, EvalError> {
        band_boundary(id, &value(self.0))
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let (_, Tangent(true_motion)) = resolver.jet(self.0, Mode::True)?;
        let (value, _) = resolver.jet(self.0, mode)?;
        Ok((lower_band(id, &value, &true_motion)?, Tangent(S::zero())))
    }
}

struct Quantize<'a, S> {
    arg: NodeId,
    step: &'a S,
    offset: &'a S,
    mode: TaxTableQuantizeMode,
}

impl<S: Scalar> Quantize<'_, S> {
    fn position(&self, id: OperationSite<'_>, arg: &S) -> Result<S, EvalError> {
        let scaled = arg.quotient(self.step, id)?;
        match self.mode {
            TaxTableQuantizeMode::Floor => Ok(scaled),
            TaxTableQuantizeMode::Round => scaled.add(&S::half(), id),
        }
    }

    fn band_value(&self, id: OperationSite<'_>, band: &S) -> Result<S, EvalError> {
        self.step.mul(band, id)?.add(self.offset, id)
    }

    fn quantize(&self, id: OperationSite<'_>, arg: &S) -> Result<S, EvalError> {
        self.band_value(id, &self.position(id, arg)?.floor(id)?)
    }
}

pub fn tax_table_quantize(arg: f64, step: f64, offset: f64, mode: TaxTableQuantizeMode) -> f64 {
    Quantize {
        arg: 0,
        step: &step,
        offset: &offset,
        mode,
    }
    .quantize(OperationSite::unmetered(0), &arg)
    .unwrap()
}

impl<S: Scalar> Definition<S> for Quantize<'_, S> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Unary(self.arg))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<S, EvalError> {
        self.quantize(id, &resolver.value(self.arg)?)
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mode: Mode,
        _: impl FnMut(NodeId) -> S,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        emit(self.arg, if mode == Mode::Planning { Unit } else { Zero })?;
        Ok(())
    }

    fn boundary(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mut value: impl FnMut(NodeId) -> S,
    ) -> Result<Boundary, EvalError> {
        band_boundary(id, &self.position(id, &value(self.arg))?)
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let (_, Tangent(true_motion)) = resolver.jet(self.arg, Mode::True)?;
        let (value, tangent) = resolver.jet(self.arg, mode)?;
        // The legacy directional check adds +0 in Floor mode. Keep that
        // position for the comparison and retain the value rule's signed zero.
        let position = self.position(id, &value)?;
        let directional_position = match self.mode {
            TaxTableQuantizeMode::Floor => position.add(&S::zero(), id)?,
            TaxTableQuantizeMode::Round => position.clone(),
        };
        let band = directional_position.floor(id)?;
        let limit = if directional_position.eqv(&band, id)? && true_motion.lt(&S::zero(), id)? {
            self.band_value(id, &band.sub(&S::one(), id)?)?
        } else {
            self.band_value(id, &position.floor(id)?)?
        };
        Ok((
            limit,
            if mode == Mode::Planning {
                tangent
            } else {
                Tangent(S::zero())
            },
        ))
    }
}

pub(crate) fn progressive_tax<S: Scalar>(
    id: OperationSite<'_>,
    brackets: &[impl BracketView<S>],
    income: &S,
) -> Result<S, EvalError> {
    if income.le(&S::zero(), id)? {
        return Ok(S::zero());
    }
    positive_income_tax(id, brackets, income, true)
}

fn positive_income_tax<S: Scalar>(
    id: OperationSite<'_>,
    brackets: &[impl BracketView<S>],
    income: &S,
    include_threshold: bool,
) -> Result<S, EvalError> {
    let mut tax = S::zero();
    let mut prev_threshold = S::zero();
    if brackets.is_empty() {
        return Ok(tax);
    }

    for bracket in brackets {
        let Some(threshold) = bracket.threshold() else {
            return tax.add(
                &income.sub(&prev_threshold, id)?.mul(bracket.rate(), id)?,
                id,
            );
        };
        let in_band = if include_threshold {
            income.le(threshold, id)?
        } else {
            income.lt(threshold, id)?
        };
        if in_band {
            return tax.add(
                &income.sub(&prev_threshold, id)?.mul(bracket.rate(), id)?,
                id,
            );
        }
        tax = tax.add(
            &threshold
                .sub(&prev_threshold, id)?
                .mul(bracket.rate(), id)?,
            id,
        )?;
        prev_threshold = threshold.clone();
    }

    let last = brackets.last().unwrap();
    tax.add(&income.sub(&prev_threshold, id)?.mul(last.rate(), id)?, id)
}

pub fn bracket_tax(brackets: &[Bracket], income: f64) -> f64 {
    progressive_tax(OperationSite::unmetered(0), brackets, &income).unwrap()
}

/// None denotes the legacy reverse convention, with zero local slope at
/// the origin and the lower rate at positive thresholds.
fn bracket_rate<S: Scalar>(
    id: OperationSite<'_>,
    brackets: &[impl BracketView<S>],
    income: &S,
    motion: Option<&S>,
) -> Result<S, EvalError> {
    let zero = S::zero();
    let left_or_stationary = match motion {
        Some(motion) => motion.le(&zero, id)?,
        None => true,
    };
    let below_origin = if motion.is_none() {
        income.le(&zero, id)?
    } else {
        income.lt(&zero, id)? || (income.eqv(&zero, id)? && left_or_stationary)
    };
    if below_origin {
        return Ok(zero);
    }
    for bracket in brackets {
        let Some(threshold) = bracket.threshold() else {
            return Ok(bracket.rate().clone());
        };
        if income.lt(threshold, id)? || (income.eqv(threshold, id)? && left_or_stationary) {
            return Ok(bracket.rate().clone());
        }
    }
    Ok(brackets
        .last()
        .map_or(zero, |bracket| bracket.rate().clone()))
}

pub fn marginal_rate(brackets: &[Bracket], income: f64) -> f64 {
    bracket_rate(OperationSite::unmetered(0), brackets, &income, None).unwrap()
}

fn bracket_rows<'g, S, G: Tables<S>>(
    context: &Context<'g, G>,
    table: &TableId,
) -> Result<&'g [G::Bracket], EvalError> {
    context
        .graph
        .brackets(context.status, table)
        .ok_or_else(|| EvalError::TableNotFound(table.clone()))
}

struct BracketTax<'a>(&'a TableId, NodeId);

impl<S: Scalar> Definition<S> for BracketTax<'_> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        context: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::BracketIncome(
            self.1,
            bracket_rows(&context, self.0)?,
        ))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<S, EvalError> {
        let brackets = bracket_rows(&context, self.0)?;
        progressive_tax(id, brackets, &resolver.value(self.1)?)
    }

    fn partials(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        _: Mode,
        mut value: impl FnMut(NodeId) -> S,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        if let Some(brackets) = context.graph.brackets(context.status, self.0) {
            emit(
                self.1,
                Scale(Partial(bracket_rate(id, brackets, &value(self.1), None)?)),
            )?;
        }
        Ok(())
    }

    fn boundary(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mut value: impl FnMut(NodeId) -> S,
    ) -> Result<Boundary, EvalError> {
        let income = value(self.1);
        if let Some(brackets) = context.graph.brackets(context.status, self.0) {
            if income.eqv(&S::zero(), id)? {
                return Ok(ContinuousTie);
            }
            for bracket in brackets {
                if let Some(threshold) = bracket.threshold() {
                    if threshold.is_finite() && income.eqv(threshold, id)? {
                        return Ok(ContinuousTie);
                    }
                }
            }
        }
        Ok(Smooth)
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let (income, Tangent(motion)) = resolver.jet(self.1, mode)?;
        let brackets = context
            .graph
            .brackets(context.status, self.0)
            .ok_or_else(|| EvalError::TableNotFound(self.0.clone()))?;
        let rate = bracket_rate(id, brackets, &income, Some(&motion))?;
        Ok((
            progressive_tax(id, brackets, &income)?,
            Tangent(rate.mul(&motion, id)?),
        ))
    }
}

fn reduction<S: Scalar>(
    id: OperationSite<'_>,
    threshold: &S,
    rate: &S,
    income: &S,
) -> Result<S, EvalError> {
    income.sub(threshold, id)?.mul(rate, id)
}

fn reduced_benefit<S: Scalar>(
    id: OperationSite<'_>,
    base: &S,
    threshold: &S,
    rate: &S,
    income: &S,
) -> Result<S, EvalError> {
    if income.le(threshold, id)? {
        return Ok(base.clone());
    }
    base.sub(&reduction(id, threshold, rate, income)?, id)?
        .max_value(&S::zero(), id)
}

fn phase_out_slope<S: Scalar>(
    id: OperationSite<'_>,
    base: &S,
    threshold: &S,
    rate: &S,
    income: &S,
) -> Result<S, EvalError> {
    if income.le(threshold, id)? || reduction(id, threshold, rate, income)?.ge(base, id)? {
        Ok(S::zero())
    } else {
        rate.neg(id)
    }
}

pub fn phase_out(base: f64, threshold: f64, rate: f64, income: f64) -> f64 {
    reduced_benefit(
        OperationSite::unmetered(0),
        &base,
        &threshold,
        &rate,
        &income,
    )
    .unwrap()
}

pub fn phase_out_gradient(base: f64, threshold: f64, rate: f64, income: f64) -> f64 {
    phase_out_slope(
        OperationSite::unmetered(0),
        &base,
        &threshold,
        &rate,
        &income,
    )
    .unwrap()
}

struct PhaseOut<'a, S> {
    base: &'a S,
    threshold: &'a ByStatus<S>,
    rate: &'a S,
    agi: NodeId,
}

impl<S: Scalar> Definition<S> for PhaseOut<'_, S> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Unary(self.agi))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<S, EvalError> {
        let threshold = self.threshold.get(context.status);
        reduced_benefit(
            id,
            self.base,
            threshold,
            self.rate,
            &resolver.value(self.agi)?,
        )
    }

    fn partials(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        _: Mode,
        mut value: impl FnMut(NodeId) -> S,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        let threshold = self.threshold.get(context.status);
        emit(
            self.agi,
            Scale(Partial(phase_out_slope(
                id,
                self.base,
                threshold,
                self.rate,
                &value(self.agi),
            )?)),
        )?;
        Ok(())
    }

    fn boundary(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mut value: impl FnMut(NodeId) -> S,
    ) -> Result<Boundary, EvalError> {
        let agi = value(self.agi);
        let threshold = self.threshold.get(context.status);
        Ok(
            if agi.eqv(threshold, id)?
                || (!self.rate.eqv(&S::zero(), id)?
                    && agi.eqv(&threshold.add(&self.base.quotient(self.rate, id)?, id)?, id)?)
            {
                ContinuousTie
            } else {
                Smooth
            },
        )
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let (income, Tangent(motion)) = resolver.jet(self.agi, mode)?;
        let threshold = self.threshold.get(context.status);
        let zero = S::zero();
        if income.lt(threshold, id)? || (income.eqv(threshold, id)? && motion.le(&zero, id)?) {
            return Ok((self.base.clone(), Tangent(zero)));
        }
        let remaining = self
            .base
            .sub(&reduction(id, threshold, self.rate, &income)?, id)?;
        let slope = self.rate.neg(id)?.mul(&motion, id)?;
        Ok((
            remaining.max_value(&zero, id)?,
            Tangent(if remaining.lt(&zero, id)? {
                zero
            } else if remaining.eqv(&zero, id)? {
                slope.max_value(&zero, id)?
            } else {
                slope
            }),
        ))
    }
}

struct Status<'a>(&'a ByStatus<NodeId>);

impl<S: Scalar> Definition<S> for Status<'_> {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        context: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Forward(*self.0.get(context.status)))
    }

    fn value(
        self,
        _: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<S, EvalError> {
        resolver.value(*self.0.get(context.status))
    }

    fn partials(
        self,
        _: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        _: Mode,
        _: impl FnMut(NodeId) -> S,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        emit(*self.0.get(context.status), Unit)?;
        Ok(())
    }

    fn boundary(
        self,
        _: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: impl FnMut(NodeId) -> S,
    ) -> Result<Boundary, EvalError> {
        Ok(Smooth)
    }

    fn direction(
        self,
        _: OperationSite<'_>,
        context: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        resolver.jet(*self.0.get(context.status), mode)
    }
}

pub(crate) struct IfPositive {
    pub(crate) condition: NodeId,
    then: NodeId,
    otherwise: NodeId,
}

impl IfPositive {
    pub(crate) fn selected<S: Scalar>(
        &self,
        condition: &S,
        id: OperationSite<'_>,
    ) -> Result<NodeId, EvalError> {
        Ok(if condition.gt(&S::zero(), id)? {
            self.then
        } else {
            self.otherwise
        })
    }
}

impl<S: Scalar> Definition<S> for IfPositive {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    fn point_start<'g, G: Tables<S>>(
        self,
        _: Context<'g, G>,
    ) -> Result<PointStart<'g, S, G::Bracket>, EvalError> {
        Ok(PointStart::Select(self))
    }

    fn value(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        resolver: &mut impl ValueResolver<S>,
    ) -> Result<S, EvalError> {
        let condition = resolver.value(self.condition)?;
        resolver.value(self.selected(&condition, id)?)
    }

    fn partials(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        _: Mode,
        mut value: impl FnMut(NodeId) -> S,
        mut emit: impl FnMut(NodeId, LocalPartial<S>) -> Result<(), EvalError>,
    ) -> Result<(), EvalError> {
        emit(self.selected(&value(self.condition), id)?, Unit)?;
        Ok(())
    }

    fn boundary(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mut value: impl FnMut(NodeId) -> S,
    ) -> Result<Boundary, EvalError> {
        Ok(if value(self.condition).eqv(&S::zero(), id)? {
            Deferred(self.condition)
        } else {
            Smooth
        })
    }

    fn direction(
        self,
        id: OperationSite<'_>,
        _: Context<'_, impl Tables<S>>,
        mode: Mode,
        resolver: &mut impl DirectionResolver<S>,
    ) -> Result<Jet<S>, EvalError> {
        let (_, Tangent(true_motion)) = resolver.jet(self.condition, Mode::True)?;
        let (condition, Tangent(motion)) = resolver.jet(self.condition, mode)?;
        let zero = S::zero();
        if condition.gt(&zero, id)? || (condition.eqv(&zero, id)? && true_motion.gt(&zero, id)?) {
            resolver.selected(self.then);
            return resolver.jet(self.then, mode);
        }
        let legal = resolver.jet(self.otherwise, mode)?;
        if condition.eqv(&zero, id)?
            && true_motion.eqv(&zero, id)?
            && mode == Mode::Planning
            && motion.gt(&zero, id)?
        {
            match resolver.probe(self.then, mode) {
                Ok(candidate) if candidate.0.eqv(&legal.0, id)? => {
                    resolver.selected(self.then);
                    return Ok(candidate);
                }
                Err(error @ EvalError::ResourceLimit(_)) => return Err(error),
                _ => {}
            }
        }
        resolver.selected(self.otherwise);
        Ok(legal)
    }
}

#[cfg(test)]
thread_local! {
    pub(crate) static DERIVATIVE_RECORDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
pub(crate) fn count_derivative_record() {
    DERIVATIVE_RECORDS.with(|count| count.set(count.get() + 1));
}

#[cfg(test)]
#[path = "op_corpus_tests.rs"]
mod corpus;

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
#[path = "operations_directional.rs"]
pub(crate) mod certified;
