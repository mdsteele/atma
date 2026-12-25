use atma::addr::{AlignTryFromError, BitWidth};
use atma::expr::{
    DeclareError, ExprEvalError, ExprFuncEvalError, ExprNotStaticReason,
    ExprType, ExprTypeError,
};
use atma::link::{ConfigAttr, ConfigEntryKind, ConfigError, LinkConfig};
use num_bigint::BigInt;
use std::assert_matches;
use std::collections::HashMap;
use std::rc::Rc;

//===========================================================================//

fn config_errors(source: &str) -> Vec<ConfigError> {
    let config_path = Rc::<str>::from("input");
    let config_source = Rc::<str>::from(source);
    let mut cache = atma::error::StrSrcCache::new();
    cache.add_source(config_path.clone(), config_source.clone());
    let cfg = HashMap::new();
    match LinkConfig::from_source(&mut cache, cfg, config_path, &config_source)
    {
        Ok(_) => vec![],
        Err(errs) => errs.into_iter().collect::<Vec<_>>(),
    }
}

//===========================================================================//

#[test]
fn assertion_condition_type_error() {
    let source = r#"
    .ASSERT 42
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::ExprTypeError {
            context: _,
            error: ExprTypeError::CannotUseTypeAsPredicate {
                expr_span: _,
                expr_type: ExprType::Integer,
            },
        }]
    );
}

#[test]
fn assertion_message_type_error() {
    let source = r#"
    .ASSERT %true, 42
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::ExprTypeError {
            context: _,
            error: ExprTypeError::CannotUseTypeAsErrorMessage {
                expr_span: _,
                expr_type: ExprType::Integer,
            },
        }]
    );
}

#[test]
fn assertion_statically_failed() {
    let source = r#"
    .ASSERT %false
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::StaticEvalError{
            context: _,
            error: ExprEvalError::FuncEvalError {
                arg_span: _,
                error: ExprFuncEvalError::ErrorMessage(message),
            },
        },
    ] if &**message == "Assertion failed");
}

#[test]
fn attr_type_error() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=%true
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::AttrTypeError{
            attribute: ConfigAttr::AddrspaceBits,
            expr_type: ExprType::Boolean,
            valid_types,
            ..
        },
    ] if valid_types == &[ExprType::Integer]);
}

#[test]
fn bottom_entity_attr() {
    let source = r#"
    .REGIONS {
        RAM: space=%error("foobar"), start=$0000, size=$1000
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::NonStaticAttr {
            attribute: ConfigAttr::RegionSpace,
            reason: ExprNotStaticReason::StaticEvalError {
                error: ExprEvalError::FuncEvalError {
                    error: ExprFuncEvalError::ErrorMessage(message),
                    ..
                },
            },
            ..
        },
    ] if &**message == "foobar");
}

#[test]
fn bottom_int_attr() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=%error("foobar")
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::NonStaticAttr {
            attribute: ConfigAttr::AddrspaceBits,
            reason: ExprNotStaticReason::StaticEvalError {
                error: ExprEvalError::FuncEvalError {
                    error: ExprFuncEvalError::ErrorMessage(message),
                    ..
                },
            },
            ..
        },
    ] if &**message == "foobar");
}

#[test]
fn duplicate_attr_name() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16, bits=16
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::DuplicateAttrName{
            entry_name,
            attr_name,
            ..
        },
    ] if &**entry_name == "CPU" && &**attr_name == "bits");
}

#[test]
fn duplicate_entry_name() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16
        CPU: bits=16
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::DuplicateEntryName{ entry_name, .. },
    ] if &**entry_name == "CPU");
}

#[test]
fn duplicate_export() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16
    }
    .EXPORTS {
        PPUCTRL: space=CPU, addr=$2000
        PPUCTRL: space=CPU, addr=$2008
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::DuplicateExport{ symbol_name, .. },
    ] if &**symbol_name == "PPUCTRL");
}

#[test]
fn export_imported_symbol() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16
    }
    .IMPORT PPUCTRL
    .EXPORTS {
        PPUCTRL: space=CPU, addr=$2000
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::ExportImportedSymbol{ symbol_name, .. },
    ] if &**symbol_name == "PPUCTRL");
}

#[test]
fn invalid_alignment_value() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16
    }
    .REGIONS {
        ROM: space=CPU, start=0, size=$8000
    }
    .SECTIONS {
        CODE: region=ROM, align=$18
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::InvalidAlignmentAttr{
            attribute: ConfigAttr::SectionAlign,
            error: AlignTryFromError::NotAPowerOfTwo,
            expr_value,
            ..
        },
    ] if *expr_value == BigInt::from(0x18));
}

#[test]
fn invalid_attr_name() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16, foobar=17
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::InvalidAttrName{
            entry_kind: ConfigEntryKind::Addrspace,
            attr_name,
            ..
        },
    ] if &**attr_name == "foobar");
}

#[test]
fn invalid_checksum_format_attr() {
    let source = r#"
    .CHECKSUMS {
        HeaderChecksum: sum={"u8"}, unit="foobar"
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::InvalidChecksumFormatAttr{
            attribute: ConfigAttr::ChecksumUnit,
            expr_value,
            ..
        },
    ] if &**expr_value == "foobar");
}

#[test]
fn missing_attr() {
    let source = r#"
    .ADDRSPACES {
        CPU: fill=$ff
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::MissingAttr{
            entry_name,
            attribute: ConfigAttr::AddrspaceBits,
            ..
        },
    ] if &**entry_name == "CPU");
}

#[test]
fn mutually_exclusive_checksum_attrs() {
    let source = r#"
    .CHECKSUMS {
        HeaderChecksum: sum={"u8"}, start=0, size=$4000, end=$8000
    }
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::MutuallyExclusiveAttrs {
            attribute_1: ConfigAttr::ChecksumSize,
            attribute_2: ConfigAttr::ChecksumEnd,
            ..
        }]
    );
}

#[test]
fn mutually_exclusive_section_attrs() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16
    }
    .REGIONS {
        ROM: space=CPU, start=0, size=$8000
    }
    .SECTIONS region=ROM {
        Foo: size=$100
        Bar: size=$200, mirror=Foo
        Baz: mirror=Foo, fill=$ff
    }
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [
            ConfigError::MutuallyExclusiveAttrs {
                attribute_1: ConfigAttr::SectionSize,
                attribute_2: ConfigAttr::SectionMirror,
                ..
            },
            ConfigError::MutuallyExclusiveAttrs {
                attribute_1: ConfigAttr::SectionMirror,
                attribute_2: ConfigAttr::SectionFill,
                ..
            }
        ]
    );
}

#[test]
fn non_static_attr() {
    let source = r#"
    .IMPORT Foo
    .IMPORT Bar
    .ADDRSPACES {
        CPU: bits=(Foo - Bar)
    }
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::NonStaticAttr {
            attribute: ConfigAttr::AddrspaceBits,
            reason: ExprNotStaticReason::StaticEvalError {
                error: ExprEvalError::SubtractLabelsUnresolved { .. },
            },
            ..
        }]
    );
}

#[test]
fn out_of_range_attr() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=99
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::OutOfRangeAttr{
            attribute: ConfigAttr::AddrspaceBits,
            value,
            ..
        },
    ] if *value == BigInt::from(99));
}

#[test]
fn parse_error() {
    let source = r#"
    .ADDRSPACES (
        CPU: bits=16
    )
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::ParseError { .. }]
    );
}

#[test]
fn path_not_static_error() {
    let source = r#"
    .IMPORT Foo
    .USE &Foo == 0 ? "bar.alc" : "baz.alc"
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::PathNotStatic {
            reason: ExprNotStaticReason::StaticEvalError {
                error: ExprEvalError::LabelAddressUnresolved { .. }
            },
            ..
        }]
    );
}

#[test]
fn path_type_error() {
    let source = r#"
    .USE %true
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::PathTypeError { expr_type: ExprType::Boolean, .. }]
    );
}

#[test]
fn region_range_overflow() {
    let source = r#"
    .ADDRSPACES {
        CPU: bits=16
    }
    .REGIONS {
        ROM: space=CPU, start=$c000, size=$8000
    }
    "#;
    assert_matches!(config_errors(source).as_slice(), [
        ConfigError::RegionRangeOverflow{
            entry_name,
            start,
            size,
            bit_width,
            ..
        },
    ] if (&**entry_name == "ROM"
          && u64::from(*start) == 0xc000
          && u128::from(*size) == 0x8000)
          && *bit_width == BitWidth::SIXTEEN);
}

#[test]
fn tuple_declaration_mismatch() {
    let source = r#"
    .LET (foo, bar, baz) = 7
    "#;
    assert_matches!(
        config_errors(source).as_slice(),
        [ConfigError::DeclareError {
            context: _,
            error: DeclareError::TupleDeclarationMismatch {
                lvalue_span: _,
                num_lvalue_items: 3,
                num_subexpr_items: 1,
                full_expr_span: _,
                full_expr_type: ExprType::Integer,
            },
        }]
    );
}

//===========================================================================//
