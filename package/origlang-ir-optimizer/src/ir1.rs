#[cfg(test)]
mod tests;

pub use num_traits::{CheckedAdd, CheckedDiv, CheckedMul, CheckedSub};
use origlang_ast::after_parse::BinaryOperatorKind;
use origlang_ir::IR1;
use origlang_typesystem_model::{TypedExpression, TypedIntLiteral};
use std::cmp::Ordering;

trait OutputCompareResultAsSelf: Sized + PartialOrd + PartialEq {
    fn compare_self(&self, other: &Self) -> Option<Self>;
}

trait CastFrom<T>: Sized {
    fn cast_from(value: T) -> Self;
}

macro_rules! gen_cast_from {
    ($from:ty, $to:ty) => {
        impl CastFrom<$from> for $to {
            fn cast_from(value: $from) -> Self {
                value as _
            }
        }
    };
}

gen_cast_from!(Ordering, i8);
gen_cast_from!(Ordering, i16);
gen_cast_from!(Ordering, i32);
gen_cast_from!(Ordering, i64);

impl<T: PartialOrd + PartialEq + CastFrom<Ordering>> OutputCompareResultAsSelf for T {
    fn compare_self(&self, other: &Self) -> Option<Self> {
        self.partial_cmp(other).map(T::cast_from)
    }
}

/// 二項演算子についての定数畳み込みを行う。
// TODO: 左端以外に畳み込みが行える定数項があっても、それらの項が畳み込まれない。
//       すなわち、オーバーフローがないものとして`a * 2 / 2`を最適化するとき、`a`に最適化出来ない。
//       これは`egg`クレートを導入することで解決することができる。しかし、現状の`IR1`の構成ではそれができない。
//       `egg::EGraph`を構築するためには`egg::Language`トレイトを`TypedExpression` (または、その親戚であるところの`IR1`) へ実装しなければならない。
//       しかし、`egg::Language`トレイトは`Ord`を要求する。`egg::SymbolLang`を見てみると、`Symbol` (私達で言うところの`Identifier`
//       だが、すべてのスコープを通じて一意な識別子を持つ) の内部表現が`usize`であることから、`Ord`がderiveされていた。
//       また、二項演算子においても、その両辺がノードのIDとして参照されていた。これは現状の`IR1`や`TypedExpression`では達成できない。
//       なぜならば、`IR1`と`TypedExpression`は`TypedExpression`をネストした形で保持するからだ。これはフラットな参照と相性が悪く、
//       追加の"lowering"を必要とする。
//       よって、そのケースにおける定数畳み込みを実装できるまでの間、ユーザーにはワークアラウンドとして、以下のことを要求する：
//       ```
//       print a * 2 / 2
//       ```
//       と書く代わりに、
//       ```
//       var x = 2 / 2
//       print a * x
//       ```
//       と書いて現状の不完全な実装においても同様の実装が得られるということを期待したい。
pub struct FoldBinaryOperatorInvocationWithConstant(pub Vec<IR1>);

impl FoldBinaryOperatorInvocationWithConstant {
    #[must_use = "Dropping return value implies drop optimized IRs"]
    pub fn optimize(self) -> Vec<IR1> {
        self.0
            .into_iter()
            .map(|ir| match ir {
                IR1::Output(value) => IR1::Output(Self::walk_expression(value)),
                IR1::UpdateVariable { ident, value } => IR1::UpdateVariable {
                    ident,
                    value: Self::walk_expression(value),
                },
                other => other,
            })
            .collect()
    }

    #[expect(clippy::cast_lossless, clippy::too_many_lines)]
    #[deny(clippy::as_underscore)]
    #[must_use]
    fn walk_expression(expr: TypedExpression) -> TypedExpression {
        let (lhs, rhs, operator, return_type) = match expr {
            TypedExpression::If {
                condition,
                then,
                els,
                return_type,
            } => {
                return TypedExpression::If {
                    condition: Box::new(Self::walk_expression(*condition)),
                    then: Box::new(Self::walk_expression(*then)),
                    els: Box::new(Self::walk_expression(*els)),
                    return_type,
                }
            }
            TypedExpression::Block {
                inner,
                final_expression,
                return_type,
            } => {
                return TypedExpression::Block {
                    inner,
                    final_expression: Box::new(Self::walk_expression(*final_expression)),
                    return_type,
                }
            }
            TypedExpression::Tuple { expressions } => {
                return TypedExpression::Tuple {
                    expressions: expressions.into_iter().map(Self::walk_expression).collect(),
                }
            }
            TypedExpression::BinaryOperator {
                lhs,
                rhs,
                operator,
                return_type,
            } => (lhs, rhs, operator, return_type),
            // these expressions are optimal for this path
            other => return other,
        };

        // handle recursively
        let lhs = Self::walk_expression(*lhs);
        let lhs = Box::new(lhs);
        let rhs = Self::walk_expression(*rhs);
        let rhs = Box::new(rhs);

        let lhs_ref = lhs.as_ref();
        let rhs_ref = rhs.as_ref();
        let operands = (lhs_ref, rhs_ref);

        if let (TypedExpression::IntLiteral(lhs_lit), TypedExpression::IntLiteral(rhs_lit)) =
            operands
        {
            if lhs_lit.actual_type() == rhs_lit.actual_type() {
                macro_rules! fold_opt_to_discriminator {
                    ($binary_function:expr, $arg1:expr, $arg2:expr, $into:ident) => {
                        $binary_function($arg1, $arg2).map_or_else(
                            || TypedExpression::BinaryOperator {
                                lhs,
                                rhs,
                                operator,
                                return_type,
                            },
                            |v| TypedExpression::IntLiteral(TypedIntLiteral::$into(v)),
                        )
                    };
                }

                macro_rules! fold_int_literals {
                    ($method:expr) => {
                        match (lhs_lit, rhs_lit) {
                            (TypedIntLiteral::Generic(lhs), TypedIntLiteral::Generic(rhs)) => {
                                fold_opt_to_discriminator!($method, lhs, rhs, Generic)
                            }
                            (TypedIntLiteral::Bit64(lhs), TypedIntLiteral::Bit64(rhs)) => {
                                fold_opt_to_discriminator!($method, lhs, rhs, Bit64)
                            }
                            (TypedIntLiteral::Bit32(lhs), TypedIntLiteral::Bit32(rhs)) => {
                                fold_opt_to_discriminator!($method, lhs, rhs, Bit32)
                            }
                            (TypedIntLiteral::Bit16(lhs), TypedIntLiteral::Bit16(rhs)) => {
                                fold_opt_to_discriminator!($method, lhs, rhs, Bit16)
                            }
                            (TypedIntLiteral::Bit8(lhs), TypedIntLiteral::Bit8(rhs)) => {
                                fold_opt_to_discriminator!($method, lhs, rhs, Bit8)
                            }
                            _ => unreachable!(),
                        }
                    };
                }

                macro_rules! compare_int_literals {
                    ($op:tt) => {{
                        let result = match (lhs_lit, rhs_lit) {
                            (TypedIntLiteral::Generic(lhs), TypedIntLiteral::Generic(rhs)) => {
                                lhs $op rhs
                            }
                            (TypedIntLiteral::Bit64(lhs), TypedIntLiteral::Bit64(rhs)) => {
                                lhs $op rhs
                            }
                            (TypedIntLiteral::Bit32(lhs), TypedIntLiteral::Bit32(rhs)) => {
                                lhs $op rhs
                            }
                            (TypedIntLiteral::Bit16(lhs), TypedIntLiteral::Bit16(rhs)) => {
                                lhs $op rhs
                            }
                            (TypedIntLiteral::Bit8(lhs), TypedIntLiteral::Bit8(rhs)) => lhs $op rhs,
                            _ => unreachable!(),
                        };
                        TypedExpression::BooleanLiteral(result)
                    }};
                }

                match operator {
                    // If overflowed, exit constant propagation (the behavior is unspecified, but results in a runtime error for now)
                    BinaryOperatorKind::Plus => fold_int_literals!(CheckedAdd::checked_add),
                    BinaryOperatorKind::Minus => fold_int_literals!(CheckedSub::checked_sub),
                    BinaryOperatorKind::Multiply => fold_int_literals!(CheckedMul::checked_mul),
                    BinaryOperatorKind::Divide => fold_int_literals!(CheckedDiv::checked_div),
                    BinaryOperatorKind::ThreeWay => {
                        fold_int_literals!(OutputCompareResultAsSelf::compare_self)
                    }
                    BinaryOperatorKind::More => {
                        compare_int_literals!(>)
                    }
                    BinaryOperatorKind::MoreEqual => {
                        compare_int_literals!(>=)
                    }
                    BinaryOperatorKind::Less => {
                        compare_int_literals!(<)
                    }
                    BinaryOperatorKind::LessEqual => {
                        compare_int_literals!(<=)
                    }
                    BinaryOperatorKind::Equal => {
                        compare_int_literals!(==)
                    }
                    BinaryOperatorKind::NotEqual => {
                        compare_int_literals!(!=)
                    }
                    BinaryOperatorKind::ShiftLeft | BinaryOperatorKind::ShiftRight => {
                        TypedExpression::BinaryOperator { lhs, rhs, operator, return_type }
                    }
                }
            } else {
                TypedExpression::BinaryOperator {
                    lhs,
                    rhs,
                    operator,
                    return_type,
                }
            }
        } else if let (
            TypedExpression::BooleanLiteral(lhs_lit),
            TypedExpression::BooleanLiteral(rhs_lit),
        ) = operands
        {
            match operator {
                BinaryOperatorKind::Equal => TypedExpression::BooleanLiteral(lhs_lit == rhs_lit),
                BinaryOperatorKind::NotEqual => TypedExpression::BooleanLiteral(lhs_lit != rhs_lit),
                BinaryOperatorKind::Plus
                | BinaryOperatorKind::Minus
                | BinaryOperatorKind::Multiply
                | BinaryOperatorKind::Divide
                | BinaryOperatorKind::ThreeWay
                | BinaryOperatorKind::More
                | BinaryOperatorKind::MoreEqual
                | BinaryOperatorKind::Less
                | BinaryOperatorKind::LessEqual
                | BinaryOperatorKind::ShiftLeft
                | BinaryOperatorKind::ShiftRight => TypedExpression::BinaryOperator {
                    lhs,
                    rhs,
                    operator,
                    return_type,
                },
            }
        } else {
            TypedExpression::BinaryOperator {
                lhs,
                rhs,
                operator,
                return_type,
            }
        }
    }
}

/// `if`文の条件式がリテラルの場合畳み込みを行う。
pub struct FoldIfWithConstantCondition(pub Vec<IR1>);

impl FoldIfWithConstantCondition {
    #[must_use = "return value is optimized IR, dropping it will waste it"]
    pub fn optimize(self) -> Vec<IR1> {
        self.0
            .into_iter()
            .map(|x| match x {
                IR1::Output(expression) => IR1::Output(Self::walk_expression(expression)),
                IR1::UpdateVariable { ident, value: expr } => IR1::UpdateVariable {
                    ident,
                    value: Self::walk_expression(expr),
                },
                other => other,
            })
            .collect()
    }

    fn walk_expression(expr: TypedExpression) -> TypedExpression {
        if let TypedExpression::If {
            condition,
            then,
            els,
            return_type,
        } = expr
        {
            let condition_lit = condition.as_ref();
            if let TypedExpression::BooleanLiteral(const_cond) = condition_lit {
                dbg!(&then);
                if *const_cond {
                    *then
                } else {
                    *els
                }
            } else {
                TypedExpression::If {
                    condition,
                    then,
                    els,
                    return_type,
                }
            }
        } else {
            expr
        }
    }
}

/// 中間の文がない`block`をインライン化する。
pub struct InlineSimpleBlock(pub Vec<IR1>);

impl InlineSimpleBlock {
    #[must_use = "return value is optimized IR, dropping it will waste it"]
    pub fn optimize(self) -> Vec<IR1> {
        self.0
            .into_iter()
            .map(|x| match x {
                IR1::Output(x) => IR1::Output(Self::walk_expression(x)),
                IR1::UpdateVariable { ident, value } => IR1::UpdateVariable {
                    ident,
                    value: Self::walk_expression(value),
                },
                other => other,
            })
            .collect()
    }

    fn walk_expression(checked: TypedExpression) -> TypedExpression {
        match checked {
            TypedExpression::Block {
                inner,
                final_expression,
                return_type: _,
            } if inner.is_empty() => *final_expression,
            other => other,
        }
    }
}

pub struct EliminateAfterExit(pub Vec<IR1>);

impl EliminateAfterExit {
    #[must_use = "return value is optimized IR, dropping it will waste it"]
    pub fn optimize(self) -> Vec<IR1> {
        let mut instructions = self.0;
        if let Some(exit) = instructions.iter().position(|instruction| *instruction == IR1::Exit) {
            instructions.truncate(exit + 1);
        }
        instructions
    }
}
