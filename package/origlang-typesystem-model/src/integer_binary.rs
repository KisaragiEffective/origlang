use crate::TypedIntLiteral;
use origlang_ast::after_parse::BinaryOperatorKind;
use std::cmp::Ordering;

/// The optimizer leaves overflow, division by zero, and shifts for the runtime.
#[derive(Clone, Copy)]
pub enum IntegerEvaluation {
    ConstantFold,
    Runtime,
}

pub enum IntegerBinaryResult {
    Integer(TypedIntLiteral),
    Boolean(bool),
}

impl TypedIntLiteral {
    /// Evaluates an operator on integers of the same width and kind.
    ///
    /// # Panics
    /// Runtime evaluation panics on division by zero. In builds with overflow
    /// checks enabled, it also panics on an out-of-range shift.
    #[must_use]
    pub fn evaluate_binary(
        self,
        operator: BinaryOperatorKind,
        rhs: Self,
        evaluation: IntegerEvaluation,
    ) -> Option<IntegerBinaryResult> {
        let checked = matches!(evaluation, IntegerEvaluation::ConstantFold);
        macro_rules! arithmetic {
            ($lhs:ident, $rhs:ident, $checked:ident, $wrapping:ident) => {
                if checked {
                    $lhs.$checked($rhs)?
                } else {
                    $lhs.$wrapping($rhs)
                }
            };
        }

        macro_rules! evaluate {
            ($lhs:ident, $rhs:ident, $variant:ident) => {{
                let value = match operator {
                    BinaryOperatorKind::Plus => arithmetic!($lhs, $rhs, checked_add, wrapping_add),
                    BinaryOperatorKind::Minus => arithmetic!($lhs, $rhs, checked_sub, wrapping_sub),
                    BinaryOperatorKind::Multiply => {
                        arithmetic!($lhs, $rhs, checked_mul, wrapping_mul)
                    }
                    BinaryOperatorKind::Divide => {
                        arithmetic!($lhs, $rhs, checked_div, wrapping_div)
                    }
                    BinaryOperatorKind::ShiftLeft | BinaryOperatorKind::ShiftRight if checked => {
                        return None
                    }
                    BinaryOperatorKind::ShiftLeft => $lhs << $rhs,
                    BinaryOperatorKind::ShiftRight => $lhs >> $rhs,
                    BinaryOperatorKind::ThreeWay => match $lhs.cmp(&$rhs) {
                        Ordering::Less => -1,
                        Ordering::Equal => 0,
                        Ordering::Greater => 1,
                    },
                    BinaryOperatorKind::More => {
                        return Some(IntegerBinaryResult::Boolean($lhs > $rhs))
                    }
                    BinaryOperatorKind::MoreEqual => {
                        return Some(IntegerBinaryResult::Boolean($lhs >= $rhs))
                    }
                    BinaryOperatorKind::Less => {
                        return Some(IntegerBinaryResult::Boolean($lhs < $rhs))
                    }
                    BinaryOperatorKind::LessEqual => {
                        return Some(IntegerBinaryResult::Boolean($lhs <= $rhs))
                    }
                    BinaryOperatorKind::Equal => {
                        return Some(IntegerBinaryResult::Boolean($lhs == $rhs))
                    }
                    BinaryOperatorKind::NotEqual => {
                        return Some(IntegerBinaryResult::Boolean($lhs != $rhs))
                    }
                };
                Some(IntegerBinaryResult::Integer(Self::$variant(value)))
            }};
        }

        match (self, rhs) {
            (Self::Generic(lhs), Self::Generic(rhs)) => evaluate!(lhs, rhs, Generic),
            (Self::Bit64(lhs), Self::Bit64(rhs)) => evaluate!(lhs, rhs, Bit64),
            (Self::Bit32(lhs), Self::Bit32(rhs)) => evaluate!(lhs, rhs, Bit32),
            (Self::Bit16(lhs), Self::Bit16(rhs)) => evaluate!(lhs, rhs, Bit16),
            (Self::Bit8(lhs), Self::Bit8(rhs)) => evaluate!(lhs, rhs, Bit8),
            _ => None,
        }
    }
}
