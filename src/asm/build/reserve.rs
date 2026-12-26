use super::super::env::AsmTypeEnv;
use super::super::error::{AsmError, AsmResult};
use super::check::typecheck_data_array_size;
use crate::error::Errs;
use crate::parse::AsmReserveAst;

//===========================================================================//

pub(super) fn assemble_reserve(
    env: &mut AsmTypeEnv,
    reserve_ast: AsmReserveAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    if env.current_chunk().is_none() {
        errs.push(AsmError::DirectiveNotInSection {
            directive: AsmReserveAst::DIRECTIVE,
            loc: env.make_loc(reserve_ast.directive_span),
        });
    }
    let padding = errs
        .ok(typecheck_data_array_size(
            env,
            AsmReserveAst::DIRECTIVE,
            reserve_ast.data_type,
            reserve_ast.count,
        ))
        .unwrap_or_default();
    // TODO: handle overflow
    let padding = usize::try_from(padding).unwrap();
    errs.also(env.append_chunk_padding(padding));
    errs.result()
}

//===========================================================================//
