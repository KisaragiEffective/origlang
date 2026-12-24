#[cfg(test)]
mod tests;

pub use num_traits::{CheckedAdd, CheckedDiv, CheckedMul, CheckedSub};
use origlang_ast::after_parse::BinaryOperatorKind;
use origlang_ir::IR1;
use origlang_typesystem_model::{IntegerBinaryResult, IntegerEvaluation, TypedExpression};

fn rewrite_ir_values(
    instructions: Vec<IR1>,
    rewrite: fn(TypedExpression) -> TypedExpression,
) -> Vec<IR1> {
    instructions
        .into_iter()
        .map(|instruction| match instruction {
            IR1::Output(value) => IR1::Output(rewrite_expression(value, rewrite)),
            IR1::UpdateVariable { ident, value } => IR1::UpdateVariable {
                ident,
                value: rewrite_expression(value, rewrite),
            },
            IR1::EvalAndForget { expression } => IR1::EvalAndForget {
                expression: rewrite_expression(expression, rewrite),
            },
            IR1::PushScope | IR1::PopScope | IR1::Exit => instruction,
        })
        .collect()
}

fn rewrite_expression(
    expression: TypedExpression,
    rewrite: fn(TypedExpression) -> TypedExpression,
) -> TypedExpression {
    let expression = match expression {
        TypedExpression::BinaryOperator {
            lhs,
            rhs,
            operator,
            return_type,
        } => TypedExpression::BinaryOperator {
            lhs: Box::new(rewrite_expression(*lhs, rewrite)),
            rhs: Box::new(rewrite_expression(*rhs, rewrite)),
            operator,
            return_type,
        },
        TypedExpression::If {
            condition,
            then,
            els,
            return_type,
        } => TypedExpression::If {
            condition: Box::new(rewrite_expression(*condition, rewrite)),
            then: Box::new(rewrite_expression(*then, rewrite)),
            els: Box::new(rewrite_expression(*els, rewrite)),
            return_type,
        },
        TypedExpression::Block {
            inner,
            final_expression,
            return_type,
        } => TypedExpression::Block {
            // Lowering applies the selected IR passes to each statement in the block.
            inner,
            final_expression: Box::new(rewrite_expression(*final_expression, rewrite)),
            return_type,
        },
        TypedExpression::Tuple { expressions } => TypedExpression::Tuple {
            expressions: expressions
                .into_iter()
                .map(|expr| rewrite_expression(expr, rewrite))
                .collect(),
        },
        TypedExpression::ExtractTuple { expr, index } => TypedExpression::ExtractTuple {
            expr: Box::new(rewrite_expression(*expr, rewrite)),
            index,
        },
        TypedExpression::IntLiteral(_)
        | TypedExpression::BooleanLiteral(_)
        | TypedExpression::FloatLiteral(_)
        | TypedExpression::StringLiteral(_)
        | TypedExpression::UnitLiteral
        | TypedExpression::Variable { .. } => expression,
    };
    rewrite(expression)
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
        rewrite_ir_values(self.0, Self::rewrite)
    }

    fn rewrite(expr: TypedExpression) -> TypedExpression {
        let TypedExpression::BinaryOperator {
            lhs,
            rhs,
            operator,
            return_type,
        } = expr
        else {
            return expr;
        };

        let operands = (lhs.as_ref(), rhs.as_ref());
        if let (TypedExpression::IntLiteral(lhs_lit), TypedExpression::IntLiteral(rhs_lit)) =
            operands
        {
            return match lhs_lit.evaluate_binary(
                operator,
                *rhs_lit,
                IntegerEvaluation::ConstantFold,
            ) {
                Some(IntegerBinaryResult::Integer(value)) => TypedExpression::IntLiteral(value),
                Some(IntegerBinaryResult::Boolean(value)) => TypedExpression::BooleanLiteral(value),
                None => TypedExpression::BinaryOperator {
                    lhs,
                    rhs,
                    operator,
                    return_type,
                },
            };
        }
        if let (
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
        rewrite_ir_values(self.0, Self::rewrite)
    }

    fn rewrite(expr: TypedExpression) -> TypedExpression {
        if let TypedExpression::If {
            condition,
            then,
            els,
            return_type,
        } = expr
        {
            let condition_lit = condition.as_ref();
            if let TypedExpression::BooleanLiteral(const_cond) = condition_lit {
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
        rewrite_ir_values(self.0, Self::rewrite)
    }

    fn rewrite(checked: TypedExpression) -> TypedExpression {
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
        if let Some(exit) = instructions
            .iter()
            .position(|instruction| *instruction == IR1::Exit)
        {
            instructions.truncate(exit + 1);
        }
        instructions
    }
}
