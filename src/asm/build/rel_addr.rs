use super::super::env::AsmTypeEnv;
use super::super::error::{AsmError, AsmResult};
use crate::error::Errs;
use crate::expr::{ExprLabel, ExprType};
use crate::obj::{ObjExpr, ObjPatchData, ObjPatchRelType};
use crate::parse::{AsmRelAddrAst, AsmRelType, ExprAst};

//===========================================================================//

pub(super) fn assemble_rel_addr(
    env: &mut AsmTypeEnv,
    rel_addr: AsmRelAddrAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    let directive = rel_addr.rel_type.directive();
    if env.current_chunk().is_none() {
        errs.push(AsmError::DirectiveNotInSection {
            directive,
            loc: env.make_loc(rel_addr.directive_span),
        });
    }
    let rel_type = rel_patch_type(rel_addr.rel_type);
    let (dest_expr, dest_static) = errs.with(typecheck_rel_expr(
        env,
        (directive, "destination address"),
        rel_addr.dest_expr,
    ));
    let (base_expr, base_static) = errs.with(typecheck_rel_expr(
        env,
        (directive, "base address"),
        rel_addr.base_expr,
    ));
    // TODO: Error if destination is statically out of range.
    if let (Some(dest_label), Some(base_label)) = (dest_static, base_static)
        && let Ok(delta_bigint) = dest_label.try_subtract(&base_label)
        && let Ok(delta) = rel_type.delta_value_in_range(&delta_bigint)
    {
        errs.also(env.with_chunk_data(|chunk_data| {
            rel_type.append_delta(delta, chunk_data);
            Ok(())
        }));
    } else if let (Some(dest), Some(base)) = (dest_expr, base_expr) {
        let data = ObjPatchData::Relative(rel_type, dest, base);
        errs.also(env.append_chunk_patch(data));
    }
    errs.result()
}

fn typecheck_rel_expr(
    env: &AsmTypeEnv,
    (directive, component): (&'static str, &'static str),
    expr_ast: ExprAst,
) -> ((Option<ObjExpr>, Option<ExprLabel>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let expr_span = expr_ast.span;
    let ret = match errs.with(env.typecheck_expression(expr_ast)) {
        (_, ExprType::Undefined, _) => (None, None),
        (expr, ExprType::Label, Ok(value)) => {
            (Some(expr), Some(value.unwrap_label()))
        }
        (expr, ExprType::Bottom | ExprType::Label, Err(reason)) => {
            errs.also(env.check_for_inevitable_eval_error(&reason));
            (Some(expr), None)
        }
        (_, expr_type, _) => {
            errs.push(AsmError::DirectiveExprTypeError {
                directive,
                component,
                expr_loc: env.make_loc(expr_span),
                expr_type,
                valid_types: vec![ExprType::Label],
            });
            (None, None)
        }
    };
    (ret, errs)
}

fn rel_patch_type(rel_type: AsmRelType) -> ObjPatchRelType {
    match rel_type {
        AsmRelType::R16Link => ObjPatchRelType::R16Link,
        AsmRelType::R16S8 => ObjPatchRelType::R16S8,
        AsmRelType::R16S16le => ObjPatchRelType::R16S16le,
        AsmRelType::R16U8 => ObjPatchRelType::R16U8,
        AsmRelType::R16U16le => ObjPatchRelType::R16U16le,
    }
}

//===========================================================================//
