use super::{Test, TestFailureCause};
use origlang_runtime::TypeBox;

#[test]
fn tuple_binding_does_not_change_equality_operands() {
    let src = "var x = true\nvar (x, b) = (1, x == true)\nprint x\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![TypeBox::NonCoercedInteger(1), TypeBox::Boolean(true)]
    );
}

#[test]
fn tuple_binding_does_not_change_arithmetic_operands() {
    let src = "var x = 1\nvar (x, b) = (true, x + 1)\nprint x\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![TypeBox::Boolean(true), TypeBox::NonCoercedInteger(2)]
    );
}

#[test]
fn tuple_binding_does_not_change_if_condition() {
    let src = "var x = true\nvar (x, b) = (1, if x then 2 else 3)\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![TypeBox::NonCoercedInteger(2)]
    );
}

#[test]
fn tuple_binding_does_not_replace_extraction_source() {
    let src = "var t = (1, 2)\nvar (t, b) = t\nprint t\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![TypeBox::NonCoercedInteger(1), TypeBox::NonCoercedInteger(2)]
    );
}

#[test]
fn tuple_binding_does_not_shrink_extraction_source() {
    let src = "var t = ((1, 2), 3, 4)\nvar (t, b, c) = t\nprint b\nprint c\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![TypeBox::NonCoercedInteger(3), TypeBox::NonCoercedInteger(4)]
    );
}

#[test]
fn tuple_binding_preserves_nested_shadowing() {
    let src = "var t = (true, (2, 3))\nvar (t, (b, c)) = t\nprint t\nprint b\nprint c\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![
            TypeBox::Boolean(true),
            TypeBox::NonCoercedInteger(2),
            TypeBox::NonCoercedInteger(3)
        ]
    );
}

#[test]
fn tuple_binding_evaluates_discarded_elements_once_before_binding() {
    let src = "var x = 7\nvar (x, _, b) = (true, block\nprint x\n0\nend, block\nprint x\n(x)\nend)\nprint x\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![
            TypeBox::NonCoercedInteger(7),
            TypeBox::NonCoercedInteger(7),
            TypeBox::Boolean(true),
            TypeBox::NonCoercedInteger(7)
        ]
    );
}

#[test]
fn tuple_binding_evaluates_if_source_once() {
    let src =
        "var (a, b) = if true then block\nprint 99\n(1, 2)\nend else (3, 4)\nprint a\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![
            TypeBox::NonCoercedInteger(99),
            TypeBox::NonCoercedInteger(1),
            TypeBox::NonCoercedInteger(2)
        ]
    );
}

#[test]
fn comparisons_have_boolean_type() {
    for suffix in ["", "i8", "i16", "i32", "i64"] {
        for operator in ["<", "<=", ">", ">="] {
            let src =
                format!("var b: Bool = 1{suffix} {operator} 2{suffix}\nprint if b then 3 else 4\n");
            let expected = if operator.starts_with('<') { 3 } else { 4 };
            assert_eq!(
                Test::evaluated_expressions(&src).unwrap(),
                vec![TypeBox::NonCoercedInteger(expected)]
            );
            let src = format!("print (1{suffix} {operator} 2{suffix}) + 1{suffix}\n");
            assert!(matches!(
                Test::evaluated_expressions(&src),
                Err(TestFailureCause::TypeChecker(_))
            ));
        }
    }
}

#[test]
fn block_variables_do_not_escape() {
    let src = "block\nvar x = 42\nend\nprint x\n";
    assert!(matches!(
        Test::evaluated_expressions(src),
        Err(TestFailureCause::TypeChecker(_))
    ));
}

#[test]
fn shadowing_restores_outer_type() {
    let src = "var x = 1\nblock\nvar x = true\nprint x\nend\nx = 2\nprint x\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![TypeBox::Boolean(true), TypeBox::NonCoercedInteger(2)]
    );
}

#[test]
fn if_branches_do_not_share_variables() {
    let src = "print if true then block\nvar x = 1\n1\nend else block\n(x)\nend\n";
    assert!(matches!(
        Test::evaluated_expressions(src),
        Err(TestFailureCause::TypeChecker(_))
    ));
}

#[test]
fn block_final_expression_sees_local_variables() {
    let src = "var x = 1\nprint block\nvar x = 42\n(x)\nend\nprint x\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![
            TypeBox::NonCoercedInteger(42),
            TypeBox::NonCoercedInteger(1)
        ]
    );
}

#[test]
fn tuple_destruction_preserves_block_effects() {
    let src = "var (a, b) = block\nprint 99\nvar x = 1\n((x), 2)\nend\nprint a\nprint b\n";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        vec![
            TypeBox::NonCoercedInteger(99),
            TypeBox::NonCoercedInteger(1),
            TypeBox::NonCoercedInteger(2)
        ]
    );
}

#[test]
fn tuple_destruction_requires_matching_arity() {
    for src in [
        "var (a, b, c) = (1, 2)\n",
        "var (a, b) = (1, 2, 3)\n",
        "var (a, (b, c)) = (1, (2, 3, 4))\n",
        "var x = (1, 2)\nvar (a, b, c) = x\n",
        "var (a, b) = block\n(1, 2, 3)\nend\n",
    ] {
        assert!(
            matches!(
                Test::evaluated_expressions(src),
                Err(TestFailureCause::TypeChecker(_))
            ),
            "{src}"
        );
    }
}

#[test]
fn shifts_require_integer_operands() {
    for operator in ["<<", ">>"] {
        for value in ["true", "\"a\"", "()", "(1, 2)"] {
            let src = format!("print {value} {operator} {value}\n");
            assert!(
                matches!(
                    Test::evaluated_expressions(&src),
                    Err(TestFailureCause::TypeChecker(_))
                ),
                "{src}"
            );
        }
    }
}

#[test]
fn block_final_expression_can_start_with_identifier() {
    for expr in ["x", "x + 1", "(x)", "if true then x else 0"] {
        let src = format!("var x = 42\nprint block\n{expr}\nend\n");
        let expected = if expr == "x + 1" { 43 } else { 42 };
        assert_eq!(
            Test::evaluated_expressions(&src).unwrap(),
            vec![TypeBox::NonCoercedInteger(expected)]
        );
    }
}

#[test]
fn malformed_input_terminates_with_a_syntax_error() {
    use std::sync::mpsc;
    use std::time::Duration;

    for src in ["@", "@print 1", "print \"雪", "print 雪@",
                "block\n    print 1\n\n", "print block\n    print 1\n",
                "print block\n    1\n", "block"] {
        let (sender, receiver) = mpsc::channel();
        std::thread::spawn(move || {
            let _ = sender.send(Test::ast(src));
        });
        let result = receiver.recv_timeout(Duration::from_secs(2))
            .unwrap_or_else(|err| panic!("parser did not return for {src:?}: {err}"));
        assert!(matches!(result, Err(TestFailureCause::Parser(_))), "{src:?}");
    }
}

#[test]
fn eof_uses_the_end_of_the_source() {
    use origlang_parser::error::ParserErrorInner;
    use origlang_source_span::SourcePosition;

    let Err(TestFailureCause::Parser(err)) = Test::ast("block\n    print 1\n\n  ") else {
        panic!("expected an unclosed block error");
    };
    assert_eq!(err.kind(), &ParserErrorInner::UnclosedBlock);
    assert_eq!(*err.position(), SourcePosition::try_new((4, 3)).unwrap());

    for src in ["block\nprint", "print block\nprint", "print block\n1 +"] {
        let Err(TestFailureCause::Parser(err)) = Test::ast(src) else {
            panic!("expected an unclosed block error for {src:?}");
        };
        assert_eq!(err.kind(), &ParserErrorInner::UnclosedBlock, "{src:?}");
    }

    assert!(Test::ast("\n\n  ").unwrap().statement.is_empty());
    assert_eq!(Test::ast("print 1\n// 末尾").unwrap().statement.len(), 2);
    assert_eq!(Test::ast("print \"雪@\"").unwrap().statement.len(), 1);
}

#[test]
fn nested_print_evaluates_before_borrowing_output() {
    assert_eq!(
        Test::evaluated_expressions("print block\n    print 1\n    2\nend").unwrap(),
        vec![TypeBox::NonCoercedInteger(1), TypeBox::NonCoercedInteger(2)]
    );
}

#[test]
fn type_alias_can_refer_to_an_alias() {
    assert_eq!(
        Test::evaluated_expressions("type A = Int32\ntype B = A\nvar x: B = 1i32\nprint x").unwrap(),
        vec![TypeBox::Int32(1)]
    );
}

#[test]
fn optimized_constant_shifts_keep_runtime_semantics() {
    assert_eq!(
        Test::evaluated_expressions("print 1i32 << 2i32\nprint 4 >> 2").unwrap(),
        vec![TypeBox::Int32(4), TypeBox::NonCoercedInteger(1)]
    );
}

#[test]
fn binary_precedence_and_associativity() {
    use origlang_ast::after_parse::{BinaryOperatorKind::*, Expression};
    use origlang_ast::Statement;

    let number = |value| Expression::IntLiteral { value, suffix: None };
    let binary = Expression::binary;

    for (input, expression, value) in [
        ("1 << 2 << 1", binary(ShiftLeft, binary(ShiftLeft, number(1), number(2)), number(1)), TypeBox::NonCoercedInteger(8)),
        ("1 << 2 < 3", binary(Less, binary(ShiftLeft, number(1), number(2)), number(3)), TypeBox::Boolean(false)),
        ("1 < 2 << 3", binary(Less, number(1), binary(ShiftLeft, number(2), number(3))), TypeBox::Boolean(true)),
        ("1 + 2 * 3", binary(Plus, number(1), binary(Multiply, number(2), number(3))), TypeBox::NonCoercedInteger(7)),
        ("8 - 4 - 2", binary(Minus, binary(Minus, number(8), number(4)), number(2)), TypeBox::NonCoercedInteger(2)),
        ("1 <=> 2 < 1 << 2", binary(Less, binary(ThreeWay, number(1), number(2)), binary(ShiftLeft, number(1), number(2))), TypeBox::Boolean(true)),
    ] {
        let src = format!("print {input}");
        assert_eq!(Test::ast(&src).unwrap().statement, [Statement::Print { expression }], "{src}");
        assert_eq!(Test::evaluated_expressions(&src).unwrap(), [value], "{src}");
    }
}

#[test]
fn exit_stops_the_program_at_any_block_depth() {
    for src in [
        "print 1\nexit\nprint 2",
        "block\nprint 1\nblock\nexit\nend\nprint 2\nend\nprint 3",
        "print block\nprint 1\nexit\nprint 2\n3\nend\nprint 4",
        "print if true then block\nprint 1\nexit\n2\nend else 3\nprint 4",
        "print (block\nprint 1\nexit\n2\nend, block\nprint 3\n4\nend)",
        "print (block\nprint 1\nexit\n2\nend) + (block\nprint 3\n4\nend)",
    ] {
        assert_eq!(
            Test::evaluated_expressions(src).unwrap(),
            [TypeBox::NonCoercedInteger(1)],
            "{src}"
        );
    }
    assert_eq!(
        Test::evaluated_expressions("print if false then block\nexit\n1\nend else 2").unwrap(),
        [TypeBox::NonCoercedInteger(2)]
    );
}

#[test]
fn malformed_committed_syntax_reports_the_inner_error() {
    use origlang_parser::error::ParserErrorInner;

    for src in [
        "print (1, 2, _)\n",
        "block\nprint _\nend",
        "print block\nprint _\n42\nend",
        "print block\na = _\n42\nend",
    ] {
        let Err(TestFailureCause::Parser(err)) = Test::ast(src) else {
            panic!("expected a parser error for {src:?}");
        };
        assert_eq!(
            err.kind(),
            &ParserErrorInner::UnderscoreCanNotBeRightHandExpression,
            "{src:?}"
        );
    }

    for src in ["var x: (Int32) = 1i32", "type T = (Int32)"] {
        let Err(TestFailureCause::Parser(err)) = Test::ast(src) else {
            panic!("expected a parser error for {src:?}");
        };
        assert!(matches!(
            err.kind(),
            ParserErrorInner::InsufficientElementsForTupleLiteral(_)
        ));
    }
    assert!(Test::ast("var (a, (b, ) = (1, 2)").is_err());
}

#[test]
fn nested_block_can_be_a_statement_or_final_expression() {
    let src = "print block\nblock\nprint 1\nend\nblock\nprint 2\n3\nend\nend";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        [1, 2, 3].map(TypeBox::NonCoercedInteger)
    );
}

#[test]
fn reduced_performance_inputs_compile_and_run() {
    let text = "雪".repeat(1024);
    let prints = format!("print \"{text}\"\n").repeat(16);
    assert_eq!(
        Test::evaluated_expressions(&prints).unwrap(),
        vec![TypeBox::String(text.into_boxed_str()); 16]
    );

    let mut branches = String::from("print ");
    branches.push_str(&"if false then 0 else ".repeat(32));
    branches.push('1');
    assert_eq!(
        Test::evaluated_expressions(&branches).unwrap(),
        [TypeBox::NonCoercedInteger(1)]
    );

    let mut tuples = String::from("var t = ");
    tuples.push_str(&"(".repeat(24));
    tuples.push('1');
    tuples.push_str(&", 2)".repeat(24));
    tuples.push_str("\nprint 3");
    assert_eq!(
        Test::evaluated_expressions(&tuples).unwrap(),
        [TypeBox::NonCoercedInteger(3)]
    );
}

#[test]
fn aliases_inside_blocks_shadow_without_escaping() {
    let src = "type A = Int32\nblock\ntype B = A\ntype A = Bool\nvar x: A = true\nvar y: B = 1i32\nprint x\nprint y\nend\nvar x: A = 2i32\nprint x";
    assert_eq!(
        Test::evaluated_expressions(src).unwrap(),
        [TypeBox::Boolean(true), TypeBox::Int32(1), TypeBox::Int32(2)]
    );
    let src = "block\ntype A = Bool\nend\nvar x: A = true";
    assert!(matches!(Test::evaluated_expressions(src), Err(TestFailureCause::TypeChecker(_))));
}
