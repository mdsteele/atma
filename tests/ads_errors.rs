use atma::db::{AdsEnvironment, AdsError};
use atma::error::StrSrcCache;
use atma::expr::{DeclareError, ExprNotStaticReason, ExprType, ExprTypeError};
use atma::parse::SymbolTable;
use atma::system::SimSystem;
use num_bigint::BigInt;
use std::assert_matches;
use std::rc::Rc;

//===========================================================================//

fn ads_errors(source: &str) -> Vec<AdsError> {
    let mut cache = StrSrcCache::new();
    let path = Rc::<str>::from("input");
    let bus = atma::bus::new_ram_bus(Box::new([0u8; 0x100]));
    let cpu = atma::proc::NopProc::new();
    let system = SimSystem::new(
        vec![(Rc::from("CPU"), (Box::new(cpu), bus))],
        Vec::new(),
    );
    let symbols = SymbolTable::default();
    let output = Vec::<u8>::new();
    let mut env = AdsEnvironment::create(system, &symbols, output);
    match env.append_program(&mut cache, path, source) {
        Ok(_) => vec![],
        Err(errs) => errs.into_iter().collect::<Vec<_>>(),
    }
}

//===========================================================================//

#[test]
fn cannot_declare_builtin() {
    let source = r#"
    let %foo = 0
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::DeclareError {
            context: _,
            error: DeclareError::CannotDeclareBuiltin { name, .. },
        }
    ] if &**name == "%foo");
}

#[test]
fn cannot_declare_compound_id() {
    let source = r#"
    let foo::bar = 0
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::DeclareError {
            context: _,
            error: DeclareError::CannotDeclareCompoundId { name, .. },
        }
    ] if &**name == "foo::bar");
}

#[test]
fn cannot_declare_indexed_location() {
    let source = r#"
    let foo[0] = 0
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::DeclareError {
            context: _,
            error: DeclareError::CannotDeclareIndexedLocation {
                lvalue_span: _,
            },
        }]
    );
}

#[test]
fn cannot_declare_memory_location() {
    let source = r#"
    let [0] = 0
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::DeclareError {
            context: _,
            error: DeclareError::CannotDeclareMemoryLocation {
                lvalue_span: _,
            },
        }]
    );
}

#[test]
fn cannot_mutate_builtin() {
    let source = r#"
    set %divx = %divf
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::CannotMutateBuiltin { name, .. },
    ] if &**name == "%divx");
}

#[test]
fn cannot_mutate_immutable_variable() {
    let source = r#"
    let foo = 1
    set foo = 2
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::CannotMutateImmutableVariable { name, .. },
    ] if &**name == "foo");
}

#[test]
fn expr_type_error() {
    let source = r#"
    let foo = {1, 2, 3}#[0]
    ;;; There should be no additional errors for expressions using `foo`.
    assert foo
    error foo
    for x <- foo { \\ }
    if foo { \\ }
    let bar = &foo
    print foo
    run until at foo
    use foo
    while foo { \\ }
    with foo { \\ }
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::ExprTypeError {
            error: ExprTypeError::CannotIndexIntoType {
                indexed_type: ExprType::Integer,
                ..
            },
            ..
        }]
    );
}

#[test]
fn path_not_static() {
    let source = r#"
    var foobar_path = "foo/bar.ads"
    use foobar_path
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::PathNotStatic {
            reason: ExprNotStaticReason::Variable { name, .. },
            ..
        },
    ] if &**name == "foobar_path");
}

#[test]
fn path_type_error() {
    let source = r#"
    use 12345
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::PathTypeError { expr_type: ExprType::Integer, .. }]
    );
}

#[test]
fn proc_not_static() {
    let source = r#"
    var foo = "bar"
    with foo
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::ProcNotStatic {
            reason: ExprNotStaticReason::Variable { name, .. },
            ..
        },
    ] if &**name == "foo");
}

#[test]
fn proc_type_error() {
    let source = r#"
    with 12345
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::ProcTypeError { expr_type: ExprType::Integer, .. }]
    );
}

#[test]
fn tuple_declaration_mismatch_in_for_loop() {
    let source = r#"
    for (foo, bar, baz) <- {(1, 2), (3, 4)} { \\ }
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::DeclareError {
            context: _,
            error: DeclareError::TupleDeclarationMismatch {
                lvalue_span: _,
                num_lvalue_items: 3,
                num_subexpr_items: 2,
                full_expr_span: _,
                full_expr_type,
            },
        }
    ] if *full_expr_type == ExprType::List(Rc::new(
        ExprType::Tuple(Rc::from(vec![ExprType::Integer, ExprType::Integer]))
    )));
}

#[test]
fn tuple_declaration_mismatch_in_let_statement() {
    let source = r#"
    let (foo, (bar, baz), _) = (1, (2, 3, 4, 5), 6)
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::DeclareError {
            context: _,
            error: DeclareError::TupleDeclarationMismatch {
                lvalue_span: _,
                num_lvalue_items: 2,
                num_subexpr_items: 4,
                full_expr_span: _,
                full_expr_type,
            },
        }
    ] if *full_expr_type == ExprType::Tuple(Rc::from(vec![
        ExprType::Integer,
        ExprType::Tuple(Rc::from(vec![ExprType::Integer; 4])),
        ExprType::Integer,
    ])));
}

#[test]
fn tuple_declaration_mismatch_with_non_tuple() {
    let source = r#"
    let (foo, bar) = 3
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::DeclareError {
            context: _,
            error: DeclareError::TupleDeclarationMismatch {
                lvalue_span: _,
                num_lvalue_items: 2,
                num_subexpr_items: 1,
                full_expr_span: _,
                full_expr_type: ExprType::Integer,
            },
        }]
    );
}

#[test]
fn tuple_declaration_mismatch_with_undefined_type() {
    let source = r#"
    let foo = ((1, 2), 3)[4]  ; This is an error, so foo has no defined type.
    let (bar, baz) = foo      ; Therefore, we should report no error here.
    set foo = (5, 6)          ; But this is still an error (foo is immutable).
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::ExprTypeError {
            context: _,
            error: ExprTypeError::TupleIndexOutOfRange { index_value, .. },
        },
        AdsError::CannotMutateImmutableVariable { name, .. },
    ] if *index_value == BigInt::from(4) && &**name == "foo");
}

#[test]
fn unknown_proc() {
    let source = r#"
    with "no-such-proc"
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::UnknownProc { proc_name, .. },
    ] if &**proc_name == "no-such-proc");
}

#[test]
fn unknown_variable() {
    let source = r#"
    set foo = 1
    "#;
    assert_matches!(ads_errors(source).as_slice(), [
        AdsError::ExprTypeError {
            context: _,
            error: ExprTypeError::UnknownIdentifier { name, .. },
        }
    ] if &**name == "foo");
}

#[test]
fn wildcard_assign_op() {
    let source = r#"
    set _ += 1
    "#;
    assert_matches!(
        ads_errors(source).as_slice(),
        [AdsError::ExprTypeError {
            error: ExprTypeError::WildcardAsValue { span: _ },
            ..
        }]
    );
}

//===========================================================================//
