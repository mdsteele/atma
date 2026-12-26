use super::super::env::AsmTypeEnv;
use super::super::error::{AsmError, AsmResult};
use super::check::typecheck_static_path_expr;
use crate::error::{Errs, SrcCache};
use crate::parse::AsmBinaryAst;

//===========================================================================//

pub(super) fn assemble_binary(
    env: &mut AsmTypeEnv,
    cache: &mut dyn SrcCache,
    binary_ast: AsmBinaryAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    if env.current_chunk().is_none() {
        errs.push(AsmError::DirectiveNotInSection {
            directive: AsmBinaryAst::DIRECTIVE,
            loc: env.make_loc(binary_ast.directive_span),
        });
    }
    let path_span = binary_ast.path.span;
    if let Some(path) = errs.ok(typecheck_static_path_expr(
        env,
        AsmBinaryAst::DIRECTIVE,
        binary_ast.path,
    )) {
        let path_loc = env.make_loc(path_span);
        errs.also(env.with_chunk_data(|chunk_data| {
            cache.fetch_and_write_data(&path, chunk_data).map_err(|error| {
                Errs::one(AsmError::SrcCacheError { path, path_loc, error })
            })
        }));
    }
    errs.result()
}

//===========================================================================//
