use super::super::env::AsmTypeEnv;
use super::super::error::{AsmError, AsmResult};
use super::check::typecheck_data_array_size;
use crate::addr::{Offset, Size};
use crate::error::{Errs, SrcSpan};
use crate::parse::{AsmStructAst, IdentifierAst};
use std::collections::HashMap;
use std::rc::Rc;

//===========================================================================//

pub(super) fn define_struct(
    env: &mut AsmTypeEnv,
    struct_ast: AsmStructAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    errs.also(env.verify_not_builtin_or_reserved(&struct_ast.id));
    let mut prev_fields = HashMap::<Rc<str>, SrcSpan>::new();
    let mut fields: Vec<(IdentifierAst, Offset)> =
        Vec::with_capacity(struct_ast.fields.len());
    let mut size = Size::ZERO;
    for field_ast in struct_ast.fields {
        errs.also(env.verify_not_builtin_or_reserved(&field_ast.id));
        if let Some(prev_span) =
            prev_fields.insert(field_ast.id.name.clone(), field_ast.id.span)
        {
            errs.push(AsmError::DuplicateStructField {
                struct_name: struct_ast.id.name.clone(),
                field_name: field_ast.id.name.clone(),
                field_loc: env.make_loc(field_ast.id.span),
                prev_loc: env.make_loc(prev_span),
            });
        } else {
            let field_offset = match Offset::try_from(u128::from(size)) {
                Ok(offset) => offset,
                Err(()) => {
                    eprintln!("TODO: report overflow error");
                    Offset::MAX
                }
            };
            fields.push((field_ast.id, field_offset));
        }
        let field_size = errs
            .ok(typecheck_data_array_size(
                env,
                ".STRUCT field",
                field_ast.data_type,
                field_ast.count,
            ))
            .unwrap_or_default();
        size = size.checked_add(field_size).unwrap_or_else(|| {
            eprintln!("TODO: report overflow error");
            Size::MAX
        });
    }
    errs.also(env.declare_struct(struct_ast.id, fields, size));
    errs.result()
}

//===========================================================================//
