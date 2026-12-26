use super::super::env::{AsmDeclValue, AsmTypeEnv};
use super::super::error::{AsmError, AsmResult};
use crate::error::{Errs, SrcSpan};
use crate::expr::{DeclareEnv, DeclareError, ExprType, ExprValue};
use crate::obj::{ObjExpr, ObjExprOp};
use crate::parse::{AsmDeclareAst, DeclarationKind, IdentifierAst};

//===========================================================================//

pub(super) fn assemble_declaration(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    declare_ast: AsmDeclareAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    let expr_span = declare_ast.expression.span;
    let (expr, expr_type, expr_static) =
        errs.with(env.typecheck_expression(declare_ast.expression));
    let decl_value = match expr_static {
        Ok(static_value) => AsmDeclValue::Static(static_value),
        Err(reason) => {
            errs.also(env.check_for_inevitable_eval_error(&reason));
            AsmDeclValue::new_variable(variables, expr, reason)
        }
    };
    let mut declare_env = AsmDeclareEnv { env, variables };
    errs.also(declare_env.declare_lvalue(
        declare_ast.lvalue,
        expr_span,
        &expr_type,
        &expr_type,
        (declare_ast.kind, decl_value),
    ));
    errs.result()
}

//===========================================================================//

pub(super) struct AsmDeclareEnv<'a> {
    pub env: &'a mut AsmTypeEnv,
    pub variables: &'a mut Vec<ObjExpr>,
}

impl<'a> DeclareEnv for AsmDeclareEnv<'a> {
    type DeclData = (DeclarationKind, AsmDeclValue);
    type Error = AsmError;

    fn wrap_declare_error(&self, error: DeclareError) -> Self::Error {
        let context = self.env.current_src_context();
        AsmError::DeclareError { context, error }
    }

    fn consume_wildcard_decl(&mut self) {}

    fn consume_variable_decl(
        &mut self,
        id: IdentifierAst,
        expr_type: ExprType,
        (kind, value): (DeclarationKind, AsmDeclValue),
    ) -> AsmResult<()> {
        let arch = self.env.current_arch();
        if self.env.arch_tree().reserved_names(arch).contains(&id.name) {
            Err(Errs::one(self.wrap_declare_error(
                DeclareError::CannotDeclareReservedName {
                    name: id.name,
                    lvalue_span: id.span,
                    arch: arch.clone(),
                },
            )))
        } else {
            self.env.declare_variable(kind, &id, expr_type, value)
        }
    }

    fn expand_tuple_decl_data(
        &mut self,
        lvalue_span: SrcSpan,
        num_lvalue_items: usize,
        (kind, value): (DeclarationKind, AsmDeclValue),
    ) -> Vec<(DeclarationKind, AsmDeclValue)> {
        match value {
            AsmDeclValue::Variable(var_index, reason) => (0..num_lvalue_items)
                .map(|item_index| {
                    let item_value = AsmDeclValue::new_variable(
                        self.variables,
                        ObjExpr {
                            ops: vec![
                                ObjExprOp::GetValue(var_index),
                                ObjExprOp::TupleItem(item_index),
                            ],
                            loc: self.env.make_loc(lvalue_span),
                        },
                        reason.clone(),
                    );
                    (kind, item_value)
                })
                .collect::<Vec<_>>(),
            AsmDeclValue::Static(ExprValue::Tuple(items))
                if items.len() == num_lvalue_items =>
            {
                items
                    .iter()
                    .map(|value| (kind, AsmDeclValue::Static(value.clone())))
                    .collect()
            }
            AsmDeclValue::Static(_) => {
                // Wrong type; an error has already been reported, so just use
                // placeholder values here.
                let placeholder = AsmDeclValue::Static(ExprValue::FALSE);
                vec![(kind, placeholder); num_lvalue_items]
            }
        }
    }
}

//===========================================================================//
