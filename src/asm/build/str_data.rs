use super::super::env::AsmTypeEnv;
use super::super::error::{AsmError, AsmResult};
use super::check::bigint_range;
use crate::error::{Errs, SrcSpan};
use crate::expr::ExprType;
use crate::parse::{AsmStrDataAst, AsmStrType, ExprAst};
use num_bigint::BigInt;
use num_traits::ToPrimitive;
use std::rc::Rc;

//===========================================================================//

pub(super) fn assemble_str_data(
    env: &mut AsmTypeEnv,
    str_data_ast: AsmStrDataAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    if env.current_chunk().is_none() {
        errs.push(AsmError::DirectiveNotInSection {
            directive: str_data_ast.str_type.directive(),
            loc: env.make_loc(str_data_ast.directive_span),
        });
    }
    for expr_ast in str_data_ast.expressions {
        errs.also(assemble_str_data_expr(
            env,
            str_data_ast.str_type,
            expr_ast,
        ));
    }
    errs.result()
}

//===========================================================================//

fn assemble_str_data_expr(
    env: &mut AsmTypeEnv,
    str_type: AsmStrType,
    expr_ast: ExprAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    let expr_span = expr_ast.span;
    match errs.with(env.typecheck_expression(expr_ast)) {
        (_, ExprType::Undefined, _) => {}
        (_, ExprType::Integer, Ok(value)) => {
            errs.also(assemble_str_data_bigint(
                env,
                str_type,
                expr_span,
                value.unwrap_int_ref(),
            ));
        }
        (_, ExprType::String, Ok(value)) => {
            errs.also(assemble_str_data_string(
                env,
                str_type,
                expr_span,
                value.unwrap_str_ref(),
            ));
        }
        (
            _,
            ExprType::Bottom | ExprType::Integer | ExprType::String,
            Err(reason),
        ) => {
            errs.push(AsmError::DirectiveExprNotStatic {
                directive: str_type.directive(),
                component: "value",
                expr_loc: env.make_loc(expr_span),
                reason,
            });
        }
        (_, expr_type, _) => {
            errs.push(AsmError::DirectiveExprTypeError {
                directive: str_type.directive(),
                component: "value",
                expr_loc: env.make_loc(expr_span),
                expr_type,
                valid_types: vec![ExprType::String, ExprType::Integer],
            });
        }
    }
    errs.result()
}

fn assemble_str_data_bigint(
    env: &mut AsmTypeEnv,
    str_type: AsmStrType,
    expr_span: SrcSpan,
    bigint: &BigInt,
) -> AsmResult<()> {
    match str_type {
        AsmStrType::Ascii => {
            if let Some(byte) = bigint.to_u8()
                && byte < 0x80
            {
                env.append_chunk_data(&[byte])
            } else {
                Err(Errs::one(AsmError::InvalidAsciiValue {
                    expr_loc: env.make_loc(expr_span),
                    expr_value: bigint.clone(),
                }))
            }
        }
        AsmStrType::Chars => {
            if let Some(byte) = bigint.to_u8() {
                env.append_chunk_data(&[byte])
            } else {
                Err(Errs::one(AsmError::DirectiveExprOutOfRange {
                    directive: str_type.directive(),
                    component: "byte",
                    expr_loc: env.make_loc(expr_span),
                    expr_value: bigint.clone(),
                    valid_range: bigint_range(u8::MIN, u8::MAX),
                }))
            }
        }
        AsmStrType::Utf8 => {
            if let Some(chr) = bigint.to_u32().and_then(char::from_u32) {
                env.append_chunk_data(chr.to_string().as_bytes())
            } else {
                Err(Errs::one(AsmError::InvalidUnicodeScalarValue {
                    expr_loc: env.make_loc(expr_span),
                    expr_value: bigint.clone(),
                }))
            }
        }
    }
}

fn assemble_str_data_string(
    env: &mut AsmTypeEnv,
    str_type: AsmStrType,
    expr_span: SrcSpan,
    string: &str,
) -> AsmResult<()> {
    match str_type {
        AsmStrType::Ascii => {
            if let Some(chr) = string.chars().find(|chr| !chr.is_ascii()) {
                Err(Errs::one(AsmError::InvalidAsciiString {
                    expr_loc: env.make_loc(expr_span),
                    non_ascii_char: chr,
                }))
            } else {
                env.append_chunk_data(string.as_bytes())
            }
        }
        AsmStrType::Chars => {
            if let Some((name, charmap)) = env.current_charmap() {
                let bytes =
                    charmap.translate(string).map_err(|unmatched| {
                        Errs::one(AsmError::NoMatchingCharmapMapping {
                            charmap: name.clone(),
                            expr_loc: env.make_loc(expr_span),
                            unmatched: Rc::from(unmatched),
                        })
                    })?;
                env.append_chunk_data(bytes.as_slice())
            } else {
                Err(Errs::one(AsmError::NoCharmapSet {
                    expr_loc: env.make_loc(expr_span),
                }))
            }
        }
        AsmStrType::Utf8 => env.append_chunk_data(string.as_bytes()),
    }
}

//===========================================================================//
