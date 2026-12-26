use super::super::env::{AsmDeclValue, AsmTypeEnv};
use super::super::error::{AsmError, AsmResult};
use super::check::typecheck_static_dir_expr_as;
use crate::error::Errs;
use crate::expr::{ExprType, ExprValue};
use crate::parse::AsmEnumAst;
use num_bigint::BigInt;
use std::rc::Rc;

//===========================================================================//

pub(super) fn define_enum(
    env: &mut AsmTypeEnv,
    enum_ast: AsmEnumAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    errs.also(env.declare_fixed_value(
        &enum_ast.id,
        ExprType::Entity(Rc::from("enum")),
        AsmDeclValue::Static(ExprValue::Entity(enum_ast.id.name.clone())),
    ));
    env.begin_named_scope(enum_ast.id.name);
    let mut field_values = Vec::<ExprValue>::new();
    let mut field_value = BigInt::from(-1);
    for field_ast in enum_ast.fields {
        if let Some(expr_ast) = field_ast.expression {
            field_value = errs
                .ok(typecheck_static_dir_expr_as(
                    env,
                    (AsmEnumAst::DIRECTIVE, "value"),
                    expr_ast,
                    ExprType::Integer,
                ))
                .map(|value| value.unwrap_int())
                .unwrap_or_default()
        } else {
            field_value += 1;
        };
        errs.also(env.declare_fixed_value(
            &field_ast.id,
            ExprType::Integer,
            AsmDeclValue::Static(ExprValue::Integer(field_value.clone())),
        ));
        field_values.push(ExprValue::Integer(field_value.clone()));
    }
    errs.also(env.declare_enum_values(enum_ast.id.span, field_values));
    env.end_scope();
    errs.result()
}

//===========================================================================//
