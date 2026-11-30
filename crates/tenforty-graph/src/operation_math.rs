use crate::eval::EvalError;
use crate::exact_limits::OperationSite;
use std::cmp::Ordering;

/// Arithmetic used by one operation. The resolver owns traversal and resource
/// accounting. Arithmetic failures carry the node executing the operation.
pub(crate) trait Scalar: Clone {
    fn zero() -> Self;
    fn one() -> Self;
    fn half() -> Self;
    fn add(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError>;
    fn sub(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError>;
    fn mul(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError>;
    fn quotient(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError>;
    fn neg(&self, site: OperationSite<'_>) -> Result<Self, EvalError>;
    fn floor(&self, site: OperationSite<'_>) -> Result<Self, EvalError>;
    fn compare(&self, other: &Self, site: OperationSite<'_>)
        -> Result<Option<Ordering>, EvalError>;
    fn min_value(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(if self.le(other, site)? {
            self.clone()
        } else {
            other.clone()
        })
    }
    fn max_value(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(if self.ge(other, site)? {
            self.clone()
        } else {
            other.clone()
        })
    }
    fn eqv(&self, other: &Self, site: OperationSite<'_>) -> Result<bool, EvalError> {
        Ok(self.compare(other, site)? == Some(Ordering::Equal))
    }
    fn lt(&self, other: &Self, site: OperationSite<'_>) -> Result<bool, EvalError> {
        Ok(self.compare(other, site)? == Some(Ordering::Less))
    }
    fn le(&self, other: &Self, site: OperationSite<'_>) -> Result<bool, EvalError> {
        Ok(self.compare(other, site)?.is_some_and(Ordering::is_le))
    }
    fn gt(&self, other: &Self, site: OperationSite<'_>) -> Result<bool, EvalError> {
        Ok(self.compare(other, site)? == Some(Ordering::Greater))
    }
    fn ge(&self, other: &Self, site: OperationSite<'_>) -> Result<bool, EvalError> {
        Ok(self.compare(other, site)?.is_some_and(Ordering::is_ge))
    }
    fn is_finite(&self) -> bool;
    fn safe_integer(&self) -> Option<i128>;
}

impl Scalar for f64 {
    fn safe_integer(&self) -> Option<i128> {
        let limit = crate::fact::INTEGER_LIMIT as f64;
        (*self > -limit && *self < limit && self.fract() == 0.0).then_some(*self as i128)
    }

    fn zero() -> Self {
        0.0
    }
    fn one() -> Self {
        1.0
    }
    fn half() -> Self {
        0.5
    }

    fn add(&self, other: &Self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(self + other)
    }
    fn sub(&self, other: &Self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(self - other)
    }
    fn mul(&self, other: &Self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(self * other)
    }
    fn quotient(&self, other: &Self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(self / other)
    }
    fn neg(&self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(-self)
    }
    fn floor(&self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(f64::floor(*self))
    }
    fn compare(&self, other: &Self, _: OperationSite<'_>) -> Result<Option<Ordering>, EvalError> {
        Ok(self.partial_cmp(other))
    }
    fn min_value(&self, other: &Self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(f64::min(*self, *other))
    }
    fn max_value(&self, other: &Self, _: OperationSite<'_>) -> Result<Self, EvalError> {
        Ok(f64::max(*self, *other))
    }
    fn is_finite(&self) -> bool {
        f64::is_finite(*self)
    }
}

pub(crate) fn divide<S: Scalar>(
    site: OperationSite<'_>,
    left: &S,
    right: &S,
) -> Result<S, EvalError> {
    if right.eqv(&S::zero(), site)? {
        return Err(EvalError::DivisionByZero(site.node));
    }
    left.quotient(right, site)
}
