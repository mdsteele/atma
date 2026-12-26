use super::super::env::AsmTypeEnv;
use super::super::error::{AsmError, AsmResult};
use super::check::typecheck_dir_expr_as;
use crate::error::Errs;
use crate::expr::{
    ExprEvalError, ExprFunc, ExprFuncEvalError, ExprNotStaticReason, ExprType,
    ExprValue,
};
use crate::obj::{ObjExpr, ObjExprOp};
use crate::parse::AsmAssertAst;

//===========================================================================//

pub(super) fn assemble_assertion(
    env: &AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    assert_ast: AsmAssertAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    let condition = errs.ok(typecheck_dir_expr_as(
        env,
        (AsmAssertAst::DIRECTIVE, "condition"),
        assert_ast.condition,
        ExprType::Boolean,
    ));
    let (message_span, message_expr, message_static) = match assert_ast.message
    {
        None => {
            let message_span = assert_ast.directive_span;
            let message_value = ExprValue::from("Assertion failed");
            let message_expr = ObjExpr::constant(
                message_value.clone(),
                env.make_loc(message_span),
            );
            (message_span, message_expr, Ok(message_value))
        }
        Some(message_ast) => {
            let message_span = message_ast.span;
            match errs.ok(typecheck_dir_expr_as(
                env,
                (AsmAssertAst::DIRECTIVE, "message"),
                message_ast,
                ExprType::String,
            )) {
                None => {
                    let message_expr = ObjExpr::constant(
                        ExprValue::from(false),
                        env.make_loc(message_span),
                    );
                    let message_static = Err(ExprNotStaticReason::TypeError);
                    (message_span, message_expr, message_static)
                }
                Some((message_expr, message_static)) => {
                    (message_span, message_expr, message_static)
                }
            }
        }
    };
    let failure_expr = {
        let mut expr = message_expr;
        let func_value = ExprValue::from(ExprFunc::Error);
        expr.ops.insert(0, ObjExprOp::Push(func_value));
        expr.ops.push(ObjExprOp::Apply {
            context: env.current_src_context(),
            arg_span: message_span,
        });
        expr
    };
    match condition {
        None => {} // The assertion condition failed to typecheck.
        Some((_, Ok(ExprValue::Boolean(true)))) => {
            // The assertion condition statically succeeded.
        }
        Some((_, Ok(_))) => {
            // The assertion condition statically failed.
            match message_static {
                Ok(message_value) => {
                    // Message is statically known, so we can report the
                    // failed assertion right now.
                    errs.push(AsmError::StaticEvalError {
                        context: env.current_src_context(),
                        error: ExprEvalError::FuncEvalError {
                            arg_span: message_span,
                            error: ExprFuncEvalError::ErrorMessage(
                                message_value.unwrap_str(),
                            ),
                        },
                    });
                }
                Err(reason) => {
                    // Message is not statically known, so we have to wait
                    // until link time to report the failed assertion.
                    errs.also(env.check_for_inevitable_eval_error(&reason));
                    variables.push(failure_expr);
                }
            }
        }
        Some((mut condition_expr, Err(reason))) => {
            // The assertion condition can't be evaluated yet, so we have
            // to wait until link time to check it.
            errs.also(env.check_for_inevitable_eval_error(&reason));
            let mut failure_ops = failure_expr.ops;
            condition_expr.ops.push(ObjExprOp::SkipUnless(2));
            condition_expr.ops.push(ObjExprOp::Push(ExprValue::from(true)));
            condition_expr.ops.push(ObjExprOp::Skip(failure_ops.len()));
            condition_expr.ops.append(&mut failure_ops);
            variables.push(condition_expr);
        }
    }
    errs.result()
}

//===========================================================================//
