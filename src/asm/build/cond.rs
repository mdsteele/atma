use super::super::env::AsmTypeEnv;
use super::super::error::AsmError;
use crate::error::Errs;
use crate::expr::{ExprType, ExprTypeError};
use crate::parse::{AsmCondAst, AsmStmtAst};

//===========================================================================//

pub(super) fn select_cond_branch(
    env: &AsmTypeEnv,
    cond_ast: AsmCondAst,
) -> (Vec<AsmStmtAst>, Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let mut selected_body_ast: Option<Vec<AsmStmtAst>> = None;
    let mut directive: &'static str = AsmCondAst::IF_DIRECTIVE;
    for (pred_ast, body_ast) in
        std::iter::once(cond_ast.if_block).chain(cond_ast.elif_blocks)
    {
        let pred_span = pred_ast.span;
        let mut ambiguous_predicate: bool = true;
        match errs.with(env.typecheck_expression(pred_ast)) {
            (_, ExprType::Boolean, Ok(static_pred)) => {
                ambiguous_predicate = false;
                if selected_body_ast.is_none() && static_pred.unwrap_bool() {
                    selected_body_ast = Some(body_ast);
                }
            }
            (_, ExprType::Boolean, Err(reason)) => {
                // If a previous block was already selected, then this
                // predicate (and any future predicates) are not required to be
                // static, in case the previously-selected predicate was
                // guarding e.g. an evaluation error in this one.
                if selected_body_ast.is_none() {
                    errs.push(AsmError::DirectiveExprNotStatic {
                        directive,
                        component: "predicate",
                        expr_loc: env.make_loc(pred_span),
                        reason,
                    });
                }
            }
            (_, ExprType::Bottom | ExprType::Undefined, _) => {}
            (_, pred_type, _) => {
                errs.push(AsmError::ExprTypeError {
                    context: env.current_src_context(),
                    error: ExprTypeError::CannotUseTypeAsPredicate {
                        expr_span: pred_span,
                        expr_type: pred_type,
                    },
                });
            }
        }
        // If no block has been selected yet, and this predicate had a type
        // error or wasn't static, we can't know whether or not this block
        // should have been selected.  To avoid reporting spurious errors in
        // later blocks, select an imaginary empty block.
        if selected_body_ast.is_none() && ambiguous_predicate {
            selected_body_ast = Some(vec![]);
        }
        directive = AsmCondAst::ELIF_DIRECTIVE;
    }
    let selected_body_ast =
        selected_body_ast.or(cond_ast.else_block).unwrap_or_default();
    (selected_body_ast, errs)
}

//===========================================================================//
