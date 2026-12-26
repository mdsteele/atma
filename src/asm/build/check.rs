//! Typechecking utilities common to multiple assembly directives.

use super::super::error::{AsmError, AsmResult};
use crate::addr::Size;
use crate::asm::env::AsmTypeEnv;
use crate::error::Errs;
use crate::expr::{ExprStatic, ExprType, ExprValue};
use crate::obj::ObjExpr;
use crate::parse::{AsmDataTypeAst, ExprAst};
use num_bigint::BigInt;
use num_traits::ToPrimitive;
use std::path::Path;
use std::range::RangeInclusive;
use std::rc::Rc;

//===========================================================================//

pub(super) fn typecheck_data_array_size(
    env: &AsmTypeEnv,
    directive: &'static str,
    data_type: AsmDataTypeAst,
    count_expr: Option<ExprAst>,
) -> AsmResult<Size> {
    let type_size = env.data_type_size(data_type)?;
    let count =
        typecheck_data_type_count(env, (directive, "count"), count_expr)?;
    // TODO: error on overflow
    Ok(Size::try_from(u128::from(type_size) * u128::from(count)).unwrap())
}

fn typecheck_data_type_count(
    env: &AsmTypeEnv,
    (directive, component): (&'static str, &'static str),
    count_expr: Option<ExprAst>,
) -> AsmResult<u64> {
    if let Some(expr_ast) = count_expr {
        let expr_span = expr_ast.span;
        let expr_value = typecheck_static_dir_expr_as(
            env,
            (directive, component),
            expr_ast,
            ExprType::Integer,
        )?;
        let expr_value = expr_value.unwrap_int();
        expr_value.to_u64().ok_or_else(|| {
            Errs::one(AsmError::DirectiveExprOutOfRange {
                directive,
                component,
                expr_loc: env.make_loc(expr_span),
                expr_value,
                valid_range: bigint_range(u64::MIN, u64::MAX),
            })
        })
    } else {
        Ok(1)
    }
}

//===========================================================================//

pub(super) fn typecheck_static_dir_expr_as(
    env: &AsmTypeEnv,
    (directive, component): (&'static str, &'static str),
    expr_ast: ExprAst,
    required_type: ExprType,
) -> AsmResult<ExprValue> {
    let expr_span = expr_ast.span;
    let (_, expr_static) = typecheck_dir_expr_as(
        env,
        (directive, component),
        expr_ast,
        required_type,
    )?;
    expr_static.map_err(|reason| {
        Errs::one(AsmError::DirectiveExprNotStatic {
            directive,
            component,
            expr_loc: env.make_loc(expr_span),
            reason,
        })
    })
}

pub(super) fn typecheck_dir_expr_as(
    env: &AsmTypeEnv,
    (directive, component): (&'static str, &'static str),
    expr_ast: ExprAst,
    required_type: ExprType,
) -> AsmResult<(ObjExpr, ExprStatic)> {
    let mut errs = Errs::<AsmError>::new();
    let expr_span = expr_ast.span;
    let (expr, expr_type, expr_static) =
        errs.with(env.typecheck_expression(expr_ast));
    if !expr_type.is_subtype_of(&required_type) {
        errs.push(AsmError::DirectiveExprTypeError {
            directive,
            component,
            expr_loc: env.make_loc(expr_span),
            expr_type,
            valid_types: vec![required_type],
        });
    }
    errs.result()?;
    Ok((expr, expr_static))
}

//===========================================================================//

pub(super) fn typecheck_static_path_expr(
    env: &AsmTypeEnv,
    directive: &'static str,
    expr_ast: ExprAst,
) -> AsmResult<Rc<str>> {
    let value = typecheck_static_dir_expr_as(
        env,
        (directive, "path"),
        expr_ast,
        ExprType::String,
    )?;
    Ok(joined_path(env, value.unwrap_str_ref()))
}

/// Given a relative path appearing in this assembly source file (e.g. in a
/// `.BINARY` directive), join that path to this source file's parent
/// directory.
fn joined_path(env: &AsmTypeEnv, relative_path: &Rc<str>) -> Rc<str> {
    let src_path = &env.current_src_context().path;
    match AsRef::<Path>::as_ref(&**src_path).parent() {
        None => relative_path.clone(),
        Some(base_path) => {
            let joined = base_path.join(&**relative_path);
            // We can safely `unwrap()` the `to_str()` here because
            // `joined` was made from `Path`s that came from `str`s.
            Rc::<str>::from(joined.to_str().unwrap())
        }
    }
}

//===========================================================================//

pub(super) fn bigint_range<T: Into<BigInt>>(
    start: T,
    last: T,
) -> RangeInclusive<BigInt> {
    RangeInclusive { start: start.into(), last: last.into() }
}

//===========================================================================//
