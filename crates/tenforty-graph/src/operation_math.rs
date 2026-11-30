use crate::eval::EvalError;
use crate::graph::NodeId;

/// Arithmetic used by one operation. The resolver owns traversal and resource
/// accounting. Arithmetic failures carry the node executing the operation.
pub(crate) trait Scalar: Clone + PartialOrd {
    fn zero() -> Self;
    fn one() -> Self;
    fn half() -> Self;
    fn add(&self, other: &Self, node: NodeId) -> Result<Self, EvalError>;
    fn sub(&self, other: &Self, node: NodeId) -> Result<Self, EvalError>;
    fn mul(&self, other: &Self, node: NodeId) -> Result<Self, EvalError>;
    fn quotient(&self, other: &Self, node: NodeId) -> Result<Self, EvalError>;
    fn neg(&self, node: NodeId) -> Result<Self, EvalError>;
    fn floor(&self, node: NodeId) -> Result<Self, EvalError>;
    fn min_value(&self, other: &Self) -> Self;
    fn max_value(&self, other: &Self) -> Self;
    fn is_finite(&self) -> bool;
}

impl Scalar for f64 {
    fn zero() -> Self {
        0.0
    }
    fn one() -> Self {
        1.0
    }
    fn half() -> Self {
        0.5
    }

    fn add(&self, other: &Self, _: NodeId) -> Result<Self, EvalError> {
        Ok(self + other)
    }
    fn sub(&self, other: &Self, _: NodeId) -> Result<Self, EvalError> {
        Ok(self - other)
    }
    fn mul(&self, other: &Self, _: NodeId) -> Result<Self, EvalError> {
        Ok(self * other)
    }
    fn quotient(&self, other: &Self, _: NodeId) -> Result<Self, EvalError> {
        Ok(self / other)
    }
    fn neg(&self, _: NodeId) -> Result<Self, EvalError> {
        Ok(-self)
    }
    fn floor(&self, _: NodeId) -> Result<Self, EvalError> {
        Ok(f64::floor(*self))
    }
    fn min_value(&self, other: &Self) -> Self {
        f64::min(*self, *other)
    }
    fn max_value(&self, other: &Self) -> Self {
        f64::max(*self, *other)
    }
    fn is_finite(&self) -> bool {
        f64::is_finite(*self)
    }
}

pub(crate) fn divide<S: Scalar>(id: NodeId, left: &S, right: &S) -> Result<S, EvalError> {
    if right == &S::zero() {
        return Err(EvalError::DivisionByZero(id));
    }
    left.quotient(right, id)
}
