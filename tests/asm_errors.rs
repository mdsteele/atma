use atma::addr::AlignTryFromError;
use atma::asm::AsmError;
use atma::expr::{
    ExprEvalError, ExprFuncEvalError, ExprNotStaticReason, ExprType,
    ExprTypeError,
};
use atma::parse::BinOpAst;
use num_bigint::BigInt;
use std::assert_matches;
use std::collections::HashMap;
use std::rc::Rc;

//===========================================================================//

fn asm_errors(source: &str) -> Vec<AsmError> {
    let asm_path = Rc::<str>::from("input");
    let asm_source = Rc::<str>::from(source);
    let mut cache = atma::error::StrSrcCache::new();
    cache.add_source(asm_path.clone(), asm_source.clone());
    let cfg = HashMap::new();
    match atma::asm::assemble_source(&mut cache, cfg, asm_path, &asm_source) {
        Ok(_) => vec![],
        Err(errs) => errs.into_iter().collect::<Vec<_>>(),
    }
}

//===========================================================================//

#[test]
fn anonymous_label_reference_out_of_bounds() {
    let source = r#"
    .SECTION "TEST", arch="none"
    $:  .u8 0
    $:  .a8 $++
    $:  .a8 $----
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::ExprTypeError {
            context: _,
            error: ExprTypeError::AnonymousLabelReferenceOutOfBounds {
                reference_span: _,
                forward: true,
                reference_count: ref_count_1,
                actual_count: 1,
            },
        },
        AsmError::ExprTypeError {
            context: _,
            error: ExprTypeError::AnonymousLabelReferenceOutOfBounds {
                reference_span: _,
                forward: false,
                reference_count: ref_count_2,
                actual_count: 3,
            },
        },
    ] if ref_count_1.get() == 2 && ref_count_2.get() == 4);
}

#[test]
fn arch_has_no_endianness() {
    let source = r#"
    .SECTION "TEST", arch="none"
        .u16 1234
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::ArchHasNoEndianness { directive: ".U16", arch, .. },
    ] if &**arch == "none");
}

#[test]
fn assertion_statically_failed() {
    let source = r#"
    .ASSERT %false, "oops"
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::StaticEvalError{
            context: _,
            error: ExprEvalError::FuncEvalError {
                arg_span: _,
                error: ExprFuncEvalError::ErrorMessage(message),
            },
        },
    ] if &**message == "oops");
}

#[test]
fn cannot_use_type_as_iterator() {
    let source = r#"
    .REPEAT i <- %false {
        .u8 0
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::ExprTypeError {
            context: _,
            error: ExprTypeError::CannotUseTypeAsIterator {
                expr_span: _,
                expr_type: ExprType::Boolean,
            },
        }]
    );
}

#[test]
fn cannot_use_type_as_predicate() {
    let source = r#"
    .LET foo = -1
    .IF foo < 0 {           ; This block will be selected, therefore...
    } .ELIF {1}[foo] > 0 {  ; ...it's OK this isn't static (due to eval error).
    } .ELIF foo {           ; But a non-boolean predicate is still an error.
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::ExprTypeError {
            error: ExprTypeError::CannotUseTypeAsPredicate {
                expr_type: ExprType::Integer,
                ..
            },
            ..
        }]
    );
}

#[test]
fn charmap_key_conflict_same_key() {
    let source = r#"
    .CHARMAP "foo" {
        "ab" -> 1
        "ab" -> 2
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::CharmapKeyConflict {
            key_string,
            prev_string,
            ..
        },
    ] if &**key_string == "ab" && &**prev_string == "ab");
}

#[test]
fn charmap_key_conflict_prefix_of_key() {
    let source = r#"
    .CHARMAP "foo" {
        "abc" -> 1
        "ab" -> 2
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::CharmapKeyConflict {
            key_string,
            prev_string,
            ..
        },
    ] if &**key_string == "ab" && &**prev_string == "abc");
}

#[test]
fn charmap_key_conflict_extension_of_key() {
    let source = r#"
    .CHARMAP "foo" {
        "abc" -> 1
        "abcd" -> 2
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::CharmapKeyConflict {
            key_string,
            prev_string,
            ..
        },
    ] if &**key_string == "abcd" && &**prev_string == "abc");
}

#[test]
fn charmap_mapping_type_error() {
    let source = r#"
    .CHARMAP "foo" {
        1 -> %true
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::CharmapMappingTypeError {
            from_type: ExprType::Integer,
            to_type: ExprType::Boolean,
            ..
        }]
    );
}

#[test]
fn charmap_range_mapping_empty_byte_range() {
    let source = r#"
    .CHARMAP "foo" {
        ("A", "B") -> (1, 0)
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::CharmapRangeMappingEmptyByteRange {
            range_start: 1,
            range_last: 0,
            ..
        }]
    );
}

#[test]
fn charmap_range_mapping_empty_char_range() {
    let source = r#"
    .CHARMAP "foo" {
        ("A", " ") -> (0, 1)
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::CharmapRangeMappingEmptyCharRange {
            range_start: 'A',
            range_last: ' ',
            ..
        }]
    );
}

#[test]
fn charmap_range_mapping_invalid_char_endpoint() {
    let source = r#"
    .CHARMAP "foo" {
        ("", "ab") -> (1, 10)
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::CharmapRangeMappingInvalidCharEndpoint {
            range_endpoint: endpoint1,
            ..
        },
        AsmError::CharmapRangeMappingInvalidCharEndpoint {
            range_endpoint: endpoint2,
            ..
        },
    ] if &**endpoint1 == "" && &**endpoint2 == "ab");
}

#[test]
fn charmap_range_mapping_with_unequal_lengths() {
    let source = r#"
    .CHARMAP "foo" {
        ("A", "Z") -> (0, 26)
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::CharmapRangeMappingWithUnequalLengths {
            char_range_len: 26,
            byte_range_len: 27,
            ..
        }]
    );
}

#[test]
fn conditional_predicate_not_static() {
    let source = r#"
    .IMPORT Foo
    .IF &Foo <= $ff {
        .u8 &Foo
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::DirectiveExprNotStatic {
            directive: ".IF",
            component: "predicate",
            reason: ExprNotStaticReason::StaticEvalError {
                error: ExprEvalError::LabelAddressUnresolved { .. },
            },
            ..
        }]
    );
}

#[test]
fn charmap_byte_out_of_range() {
    let source = r#"
    .CHARMAP "Foo" {
        "a" -> 258
        "b" -> {1, 257, 3}
        ("c", "d") -> (255, 256)
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DirectiveExprOutOfRange {
            directive: ".CHARMAP",
            component: "byte",
            expr_value: value1,
            ..
        },
        AsmError::DirectiveExprOutOfRange {
            directive: ".CHARMAP",
            component: "byte",
            expr_value: value2,
            ..
        },
        AsmError::DirectiveExprOutOfRange {
            directive: ".CHARMAP",
            component: "byte",
            expr_value: value3,
            ..
        },
    ] if *value1 == BigInt::from(258) && *value2 == BigInt::from(257)
      && *value3 == BigInt::from(256));
}

#[test]
fn data_count_type_error() {
    let source = r#"
    .STRUCT Foo {
        Bar : .u8, "3"
    }
    .SECTION "TEST"
        .reserve .u16le, %true
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DirectiveExprTypeError {
            directive: ".STRUCT field",
            component: "count",
            expr_loc: _,
            expr_type: ExprType::String,
            valid_types: valid1,
        },
        AsmError::DirectiveExprTypeError {
            directive: ".RESERVE",
            component: "count",
            expr_loc: _,
            expr_type: ExprType::Boolean,
            valid_types: valid2,
        },
    ] if valid1 == &[ExprType::Integer] && valid2 == &[ExprType::Integer]);
}

#[test]
fn decl_name_is_builtin() {
    let source = r#"
    .IMPORT %sqrtc
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::AssignmentToBuiltin { name, .. },
    ] if &**name == "%sqrtc");
}

#[test]
fn declare_import_as_struct() {
    let source = r#"
    .IMPORT Foo
    .STRUCT Foo {
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NameAlreadyDeclared { full_name, .. },
    ] if &**full_name == "Foo");
}

#[test]
fn declare_label_as_variable() {
    let source = r#"
    .SECTION "TEST", arch="none"
    foo: {
      .LET bar = 0
      bar: .u8 0
    }
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NameAlreadyDeclared { full_name, .. },
    ] if &**full_name == "foo::bar");
}

#[test]
fn directive_expr_out_of_range() {
    let source = r#"
    .SECTION "TEST"
        .u8 256
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DirectiveExprOutOfRange {
            directive: ".U8",
            component: "value",
            expr_value,
            ..
        },
    ] if *expr_value == BigInt::from(256));
}

#[test]
fn directive_expr_type_error() {
    let source = r#"
    .SECTION "TEST", within="page"
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DirectiveExprTypeError {
            directive: ".SECTION",
            component: "within",
            expr_type: ExprType::String,
            valid_types,
            ..
        },
    ] if valid_types == &[ExprType::Integer]);
}

#[test]
fn directive_not_in_section() {
    let source = r#"
    .U16LE $1234
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::DirectiveNotInSection { directive: ".U16LE", .. }]
    );
}

#[test]
fn duplicate_attr_name() {
    let source = r#"
    .SECTION "TEST", align=$10, align=$10
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DuplicateAttrName { directive: ".SECTION", attr_name, .. },
    ] if &**attr_name == "align");
}

#[test]
fn duplicate_macro_placeholder() {
    let source = r#"
    .MACRO FOO %BAR, %BAR {
        .u8 %BAR
        .u8 %BAR
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DuplicateMacroPlaceholder {
            macro_name,
            placeholder_name,
            placeholder_loc: _,
            prev_loc: _,
        },
    ] if &**macro_name == "FOO" && &**placeholder_name == "%BAR");
}

#[test]
fn elsewhere_chunk_at_top_level() {
    let source = r#"
    .ELSEWHERE "TEST"
    .END
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::DirectiveNotInSection { directive: ".ELSEWHERE", loc: _ },]
    );
}

#[test]
fn enum_with_duplicate_field_name() {
    let source = r#"
    .Enum Foo {
        Bar
        Bar
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NameAlreadyDeclared {
            full_name,
            name_loc: _,
            prev_loc: _,
        },
    ] if &**full_name == "Foo::Bar");
}

#[test]
fn invalid_alignment_value() {
    let source = r#"
    .SECTION "TEST", align=$18
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::InvalidAlignmentValue {
            directive: ".SECTION",
            attr_name,
            error: AlignTryFromError::NotAPowerOfTwo,
            expr_value,
            ..
        },
    ] if &**attr_name == "align" && *expr_value == BigInt::from(0x18));
}

#[test]
fn invalid_attr_name() {
    let source = r#"
    .SECTION "TEST", blarg=0
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::InvalidAttrName {
            directive: ".SECTION",
            attr_name,
            ..
        },
    ] if &**attr_name == "blarg");
}

#[test]
fn invalid_ascii_string() {
    let source = r#"
    .SECTION "TEST"
        .ascii "foo\u{90}bar", $7f, $80
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::InvalidAsciiString { non_ascii_char: '\u{90}', .. },
        AsmError::InvalidAsciiValue { expr_value, .. },
    ] if *expr_value == BigInt::from(0x80));
}

#[test]
fn invalid_unicode_scalar_value() {
    let source = r#"
    .SECTION "TEST"
        .utf8 $df00
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::InvalidUnicodeScalarValue { expr_value, .. },
    ] if *expr_value == BigInt::from(0xdf00));
}

#[test]
fn multiple_macro_placeholders() {
    let source = r#"
    .MACRO FOO [%BAR + %BAZ] {
        .u8 %BAR
        .u8 %BAZ
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::MultipleMacroPlaceholders { .. }]
    );
}

#[test]
fn negative_repeat_count() {
    let source = r#"
    .SECTION "TEST"
    .REPEAT -5 {
        .u8 0
    }
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NegativeRepeatCount {
            expr_loc: _,
            expr_value,
        },
    ] if *expr_value == BigInt::from(-5));
}

#[test]
fn no_charmap_set() {
    let source = r#"
    .SECTION "TEST"
        .chars "foobar"
    .END
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::NoCharmapSet { expr_loc: _ }]
    );
}

#[test]
fn no_matching_charmap_mapping() {
    let source = r#"
    .CHARMAP "Foo" {
        " " -> 0
        ("a", "z") -> (1, 26)
        "<=" -> 27
        "<<" -> 28
    }
    .SECTION "TEST", charmap="Foo"
        .chars "foo <= bar <> baz << quux"
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NoMatchingCharmapMapping { charmap, expr_loc: _, unmatched },
    ] if &**charmap == "Foo" && &**unmatched == "<>");
}

#[test]
fn relative_address_type_error() {
    let source = r#"
    .SECTION "TEST"
        .r16u8 "elsewhere", %false
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DirectiveExprTypeError {
            directive: ".R16U8",
            component: "destination address",
            expr_type: ExprType::String,
            valid_types,
            ..
        },
        AsmError::DirectiveExprTypeError {
            directive: ".R16U8",
            component: "base address",
            expr_type: ExprType::Boolean,
            ..
        },
    ] if valid_types == &[ExprType::Label]);
}

#[test]
fn repeat_iterator_not_static() {
    let source = r#"
    .IMPORT Foo
    .REPEAT i <- &Foo {
        .u8 i
    }
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::DirectiveExprNotStatic {
            directive: ".REPEAT",
            component: "iterator",
            expr_loc: _,
            reason: ExprNotStaticReason::StaticEvalError {
                error: ExprEvalError::LabelAddressUnresolved { .. },
            },
        }]
    );
}

#[test]
fn section_not_at_top_level() {
    let source = r#"
    .SECTION "TEST"
    .SECTION "FOOBAR"
    .END
    .END
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::DirectiveNotAtTopLevel { directive: ".SECTION", loc: _ },]
    );
}

#[test]
fn set_list_index_statically_out_of_bounds() {
    let source = r#"
    .VAR foo = {0, 1, 2}
    .SET foo[4] = 3
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::StaticEvalError {
            context: _,
            error: ExprEvalError::ListIndexOutOfBounds {
                list_span: _,
                list_length: 3,
                index_span: _,
                index_value,
            },
        }] if *index_value == BigInt::from(4)
    );
}

#[test]
fn set_list_index_statically_out_of_bounds_with_assign_op() {
    let source = r#"
    .VAR foo = {0, 1, 2}
    .SET foo[4] += 3
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::StaticEvalError {
            context: _,
            error: ExprEvalError::ListIndexOutOfBounds {
                list_span: _,
                list_length: 3,
                index_span: _,
                index_value,
            },
        }] if *index_value == BigInt::from(4)
    );
}

#[test]
fn set_variable_immutable() {
    let source = r#"
    .LET foo = 0
    .SET foo = 1
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::CannotModifyConstant { name, .. },
    ] if &**name == "foo");
}

#[test]
fn set_variable_type_error() {
    let source = r#"
    .VAR foo = 0
    .SET foo = %false
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::VariableTypeError {
            expr_type: ExprType::Boolean,
            lvalue_type: ExprType::Integer,
            ..
        }]
    );
}

#[test]
fn set_variable_unknown() {
    let source = r#"
    .SET foo = %false
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::ExprTypeError {
            context: _,
            error: ExprTypeError::UnknownIdentifier { name, .. },
        }
    ] if &**name == "foo");
}

#[test]
fn static_eval_error_in_assignment() {
    let source = r#"
    .VAR foo = -1
    .IF foo != 0 {
      .SET foo = %sqrtf(foo)
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::StaticEvalError {
            context: _,
            error: ExprEvalError::FuncEvalError {
                arg_span: _,
                error: ExprFuncEvalError::SquareRootOfNegative(value),
            },
        }
    ] if *value == BigInt::from(-1));
}

#[test]
fn static_eval_error_in_assign_op() {
    let source = r#"
    .VAR foo = 5
    .SET foo /= 0
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::StaticEvalError {
            context: _,
            error: ExprEvalError::DivideByZero { rhs_span: _ },
        }]
    );
}

#[test]
fn type_error_in_assign_op() {
    let source = r#"
    .VAR foo = 5
    .VAR bar = "bar"
    .SET (foo, bar) += (2, "baz")
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::ExprTypeError {
            context: _,
            error: ExprTypeError::CannotApplyBinaryOpToTypes {
                op: BinOpAst::Add,
                lhs_type: ExprType::Tuple(lhs_items),
                rhs_type: ExprType::Tuple(rhs_items),
                ..
            },
        },
    ] if **lhs_items == [ExprType::Integer, ExprType::String]
      && **rhs_items == [ExprType::Integer, ExprType::String]);
}

#[test]
fn static_eval_error_in_int_data() {
    let source = r#"
    .IMPORT Foo
    .SECTION "TEST"
        ;; The `&Foo` already makes this expression not static, but we should
        ;; prefer to report the inevitable static evaluation error.
        .u8 {1, &Foo, 3, 4 / 0}[0]
    .END
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::StaticEvalError {
            context: _,
            error: ExprEvalError::DivideByZero { rhs_span: _ },
        }]
    );
}

#[test]
fn struct_with_builtin_name() {
    let source = r#"
    .STRUCT %foo {
        %bar : .u8, 2
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::AssignmentToBuiltin { loc: _, name: name1 },
        AsmError::AssignmentToBuiltin { loc: _, name: name2 },
    ] if &**name1 == "%foo" && &**name2 == "%bar");
}

#[test]
fn struct_with_duplicate_field_name() {
    let source = r#"
    .STRUCT Foo {
        Bar : .u8
        Bar : .u8
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::DuplicateStructField {
            struct_name,
            field_name,
            field_loc: _,
            prev_loc: _,
        },
    ] if &**struct_name == "Foo" && &**field_name == "Bar");
}

#[test]
fn struct_already_declared() {
    let source = r#"
    .STRUCT Foo {
    }
    .STRUCT Foo {
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NameAlreadyDeclared { full_name, .. },
    ] if &**full_name == "Foo");
}

#[test]
fn symbol_already_declared() {
    let source = r#"
    .SECTION "TEST"
    foo: .u8 1
    foo: .u8 2
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::NameAlreadyDeclared { full_name, .. },
    ] if &**full_name == "foo");
}

#[test]
fn unknown_arch() {
    let source = r#"
    .SECTION "TEST", arch="x86"
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::UnknownArch { arch, .. },
    ] if &**arch == "x86");
}

#[test]
fn unknown_charmap() {
    let source = r#"
    .CHARMAP "foo" : "bar" {
        "a" -> 1
    }
    .SECTION "TEST", charmap="quux"
        ;; TODO: If charmap is unknown, silently ignore any .CHARS directives
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::UnknownCharmap { charmap: name1, .. },
        AsmError::UnknownCharmap { charmap: name2, .. },
    ] if &**name1 == "bar" && &**name2 == "quux");
}

#[test]
fn unknown_macro_placeholder() {
    let source = r#"
    .MACRO FOO %BAR {
        .u8 %BAZ
    }
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::UnknownMacroPlaceholder { name, loc: _ },
    ] if &**name == "%BAZ");
}

#[test]
fn unknown_struct() {
    let source = r#"
    .STRUCT Foo {
        Bar : Baz, 2
    }
    .SECTION "TEST"
        .reserve Blarg
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::UnknownStruct { name: name1, loc: _ },
        AsmError::UnknownStruct { name: name2, loc: _ },
    ] if &**name1 == "Baz" && &**name2 == "Blarg");
}

#[test]
fn use_statement_not_at_top_level() {
    let source = r#"
    .SECTION "TEST"
        .use "foo"
    .END
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::DirectiveNotAtTopLevel { directive: ".USE", loc: _ },]
    );
}

#[test]
fn unmatched_macro_invocation() {
    let source = r#"
    .SECTION "TEST", arch="6502"
        XCE  ; 65C816-only instruction
    .END
    "#;
    assert_matches!(asm_errors(source).as_slice(), [
        AsmError::UnmatchedMacroInvocation { macro_name, arch, .. },
    ] if &**macro_name == "XCE" && &**arch == "6502");
}

#[test]
fn variable_with_undefined_type() {
    let source = r#"
    .LET foo = "1" ++ %false  ; The type of foo is ambiguous.
    .LET bar = foo + 3        ; No error should be generated here.
    "#;
    assert_matches!(
        asm_errors(source).as_slice(),
        [AsmError::ExprTypeError {
            error: ExprTypeError::CannotApplyBinaryOpToTypes {
                op: BinOpAst::Concat,
                lhs_type: ExprType::String,
                rhs_type: ExprType::Boolean,
                ..
            },
            ..
        }]
    );
}

//===========================================================================//
