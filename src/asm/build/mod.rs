mod assert;
mod assign;
mod binary;
mod charmap;
mod check;
mod chunk;
mod cond;
mod declare;
mod enum_;
mod int_data;
mod rel_addr;
mod repeat;
mod reserve;
mod str_data;
mod struct_;

use self::assert::assemble_assertion;
use self::assign::assemble_assignment;
use self::binary::assemble_binary;
use self::charmap::define_charmap;
use self::check::{typecheck_static_dir_expr_as, typecheck_static_path_expr};
use self::chunk::{AsmChunkAttrs, AsmWithAttrs, validate_chunk_location};
use self::cond::select_cond_branch;
use self::declare::{AsmDeclareEnv, assemble_declaration};
use self::enum_::define_enum;
use self::int_data::assemble_int_data;
use self::rel_addr::assemble_rel_addr;
use self::repeat::typecheck_iterator;
use self::reserve::assemble_reserve;
use self::str_data::assemble_str_data;
use self::struct_::define_struct;
use super::env::{AsmDeclValue, AsmTypeEnv};
use super::error::{AsmError, AsmResult};
use super::macros::MacroTable;
use super::predef::make_predefined_arch_macros;
use crate::addr::Size;
use crate::error::{Errs, SrcCache};
use crate::expr::{DeclareEnv, ExprType};
use crate::obj::{
    ObjChunk, ObjExpr, ObjFile, ObjImport, ObjSrcContext, ObjSrcLoc,
    ObjSrcParent,
};
use crate::parse::{
    AsmAssertAst, AsmBinaryAst, AsmCharmapAst, AsmChunkAst, AsmCondAst,
    AsmDeclareAst, AsmEnumAst, AsmIntDataAst, AsmInvokeAst, AsmLabelAst,
    AsmMacroAst, AsmModuleAst, AsmRelAddrAst, AsmRepeatAst, AsmReserveAst,
    AsmScopeAst, AsmSetAst, AsmStmtAst, AsmStrDataAst, AsmStructAst,
    AsmUseAst, AsmWithAst, DeclarationKind, IdentifierAst,
};
use std::collections::{BTreeMap, HashMap};
use std::rc::Rc;

//===========================================================================//

/// Assembles an object file from source code.
pub fn assemble_source(
    cache: &mut dyn SrcCache,
    cfg: HashMap<Rc<str>, Rc<str>>,
    src_path: Rc<str>,
    source_code: &str,
) -> AsmResult<ObjFile> {
    let mut errs = Errs::<AsmError>::new();
    let mut assembler = Assembler::new(cache, cfg, src_path);
    if let Some(module) = errs.ok(assembler.env.parse_source(source_code)) {
        errs.also(assembler.predeclare_module(&module));
        errs.also(assembler.expand_module(module));
    }
    errs.result()?;
    Ok(assembler.finish())
}

//===========================================================================//

struct Assembler<'a> {
    cache: &'a mut dyn SrcCache,
    macros: MacroTable,
    env: AsmTypeEnv,
    next_chunk_index: usize,
    chunks: BTreeMap<usize, ObjChunk>,
    imports: Vec<ObjImport>,
    variables: Vec<ObjExpr>,
}

impl<'a> Assembler<'a> {
    fn new(
        cache: &'a mut dyn SrcCache,
        cfg: HashMap<Rc<str>, Rc<str>>,
        root_path: Rc<str>,
    ) -> Assembler<'a> {
        let (arch_tree, macros) = make_predefined_arch_macros();
        Assembler {
            cache,
            macros,
            env: AsmTypeEnv::new(cfg, root_path, arch_tree),
            next_chunk_index: 0,
            chunks: BTreeMap::new(),
            imports: Vec::new(),
            variables: Vec::new(),
        }
    }

    /// Scans over a module AST (without expanding macros) and collects
    /// existing labels and scopes into the environment.
    fn predeclare_module(&mut self, module: &AsmModuleAst) -> AsmResult<()> {
        self.predeclare_statements(&module.statements)
    }

    /// Scans over a list of statement ASTs (without expanding macros) and
    /// collects existing labels and scopes into the environment.
    fn predeclare_statements(
        &mut self,
        statements: &[AsmStmtAst],
    ) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        for statement in statements {
            errs.also(self.predeclare_statement(statement));
        }
        errs.result()
    }

    /// Scans over a statement AST (without expanding macros) and collects
    /// existing labels and scopes into the environment.
    fn predeclare_statement(
        &mut self,
        statement: &AsmStmtAst,
    ) -> AsmResult<()> {
        match statement {
            AsmStmtAst::Assert(_) => Ok(()),
            AsmStmtAst::Binary(_) => Ok(()),
            AsmStmtAst::Charmap(_) => Ok(()),
            AsmStmtAst::Chunk(ast) => self.predeclare_statements(&ast.body),
            AsmStmtAst::Cond(_) => Ok(()),
            AsmStmtAst::Declare(_) => Ok(()),
            AsmStmtAst::Enum(_) => Ok(()),
            AsmStmtAst::Import(id) => self.env.declare_import(id),
            AsmStmtAst::IntData(_) => Ok(()),
            AsmStmtAst::Invoke(_) => Ok(()),
            AsmStmtAst::Label(ast) => self.predeclare_label(ast),
            AsmStmtAst::Macro(_) => Ok(()),
            AsmStmtAst::RelAddr(_) => Ok(()),
            AsmStmtAst::Repeat(_) => Ok(()),
            AsmStmtAst::Reserve(_) => Ok(()),
            AsmStmtAst::Scope(ast) => self.predeclare_scope(ast),
            AsmStmtAst::Set(_) => Ok(()),
            AsmStmtAst::StrData(_) => Ok(()),
            AsmStmtAst::Struct(_) => Ok(()),
            AsmStmtAst::Use(_) => Ok(()),
            AsmStmtAst::With(ast) => self.predeclare_statements(&ast.body),
        }
    }

    fn predeclare_label(&mut self, label_ast: &AsmLabelAst) -> AsmResult<()> {
        self.env.declare_label(label_ast)
    }

    fn predeclare_scope(&mut self, scope_ast: &AsmScopeAst) -> AsmResult<()> {
        if let Some(label_ast) = &scope_ast.label {
            let mut errs = Errs::<AsmError>::new();
            errs.also(self.predeclare_label(label_ast));
            if let AsmLabelAst::Named { id, .. } = label_ast {
                self.env.begin_named_scope(id.name.clone());
                errs.also(self.predeclare_statements(&scope_ast.body));
                self.env.end_scope();
            }
            errs.result()
        } else {
            Ok(())
        }
    }

    /// Consumes a module AST, expanding macros and directives into chunk data.
    fn expand_module(&mut self, module: AsmModuleAst) -> AsmResult<()> {
        self.expand_statements(module.statements)
    }

    /// Consumes a list of statement ASTs, expanding macros and directives into
    /// chunk data.
    fn expand_statements(
        &mut self,
        statements: Vec<AsmStmtAst>,
    ) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        for statement in statements {
            errs.also(self.expand_statement(statement));
        }
        errs.result()
    }

    /// Consumes a statement AST, expanding macros and directives into chunk
    /// data.
    fn expand_statement(&mut self, statement: AsmStmtAst) -> AsmResult<()> {
        match statement {
            AsmStmtAst::Assert(ast) => self.expand_assert(ast),
            AsmStmtAst::Binary(ast) => self.expand_binary(ast),
            AsmStmtAst::Charmap(ast) => self.expand_charmap(ast),
            AsmStmtAst::Chunk(ast) => self.expand_chunk(ast),
            AsmStmtAst::Cond(ast) => self.expand_conditional(ast),
            AsmStmtAst::Declare(ast) => self.expand_declaration(ast),
            AsmStmtAst::Enum(ast) => self.expand_enum(ast),
            AsmStmtAst::Import(id) => self.expand_import(id),
            AsmStmtAst::IntData(ast) => self.expand_int_data(ast),
            AsmStmtAst::Invoke(ast) => self.expand_macro_invocation(ast),
            AsmStmtAst::Label(ast) => self.expand_label(ast),
            AsmStmtAst::Macro(ast) => self.expand_macro_definition(ast),
            AsmStmtAst::RelAddr(ast) => self.expand_rel_addr(ast),
            AsmStmtAst::Repeat(ast) => self.expand_repeat(ast),
            AsmStmtAst::Reserve(ast) => self.expand_reserve(ast),
            AsmStmtAst::Scope(ast) => self.expand_scope(ast),
            AsmStmtAst::Set(ast) => self.expand_assignment(ast),
            AsmStmtAst::StrData(ast) => self.expand_str_data(ast),
            AsmStmtAst::Struct(ast) => self.expand_struct(ast),
            AsmStmtAst::Use(ast) => self.expand_use(ast),
            AsmStmtAst::With(ast) => self.expand_with(ast),
        }
    }

    fn expand_assert(&mut self, assert_ast: AsmAssertAst) -> AsmResult<()> {
        assemble_assertion(&self.env, &mut self.variables, assert_ast)
    }

    fn expand_assignment(&mut self, set_ast: AsmSetAst) -> AsmResult<()> {
        assemble_assignment(&mut self.env, &mut self.variables, set_ast)
    }

    fn expand_charmap(&mut self, charmap_ast: AsmCharmapAst) -> AsmResult<()> {
        define_charmap(&mut self.env, charmap_ast)
    }

    fn expand_conditional(&mut self, cond_ast: AsmCondAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let body_ast = errs.with(select_cond_branch(&self.env, cond_ast));
        if !body_ast.is_empty() {
            self.env.begin_unlabeled_scope();
            errs.also(self.predeclare_statements(&body_ast));
            errs.also(self.expand_statements(body_ast));
            self.env.end_scope();
        }
        errs.result()
    }

    fn expand_declaration(
        &mut self,
        declare_ast: AsmDeclareAst,
    ) -> AsmResult<()> {
        assemble_declaration(&mut self.env, &mut self.variables, declare_ast)
    }

    fn expand_enum(&mut self, enum_ast: AsmEnumAst) -> AsmResult<()> {
        define_enum(&mut self.env, enum_ast)
    }

    fn expand_import(&mut self, id_ast: IdentifierAst) -> AsmResult<()> {
        self.imports.push(ObjImport {
            full_name: id_ast.name,
            loc: self.env.make_loc(id_ast.span),
        });
        Ok(())
    }

    fn expand_macro_definition(
        &mut self,
        macro_ast: AsmMacroAst,
    ) -> AsmResult<()> {
        let arch = self.env.current_arch();
        self.macros.define(
            self.env.current_src_context(),
            arch,
            self.env.arch_tree().reserved_names(arch),
            macro_ast,
        )
    }

    fn expand_macro_invocation(
        &mut self,
        invoke_ast: AsmInvokeAst,
    ) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let context = self.env.current_src_context();
        let arches =
            self.env.arch_tree().get_all_ancestors(self.env.current_arch());
        if let Some(statements) =
            errs.ok(self.macros.expand(&context, &arches, invoke_ast))
        {
            errs.also(self.predeclare_statements(&statements));
            errs.also(self.expand_statements(statements));
        }
        errs.result()
    }

    fn expand_label(&mut self, label_ast: AsmLabelAst) -> AsmResult<()> {
        match label_ast {
            AsmLabelAst::Anonymous { span } => {
                let loc = self.env.make_loc(span);
                self.env.append_anonymous_label(loc);
                Ok(())
            }
            AsmLabelAst::Named { exported, id } => {
                if self.env.current_chunk().is_none() {
                    return Err(Errs::one(AsmError::DirectiveNotInSection {
                        directive: "label",
                        loc: self.env.make_loc(id.span),
                    }));
                };
                self.env.append_chunk_symbol(id, exported)
            }
        }
    }

    fn expand_scope(&mut self, scope_ast: AsmScopeAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        if let Some(label_ast) = scope_ast.label
            && let AsmLabelAst::Named { id, .. } = &label_ast
        {
            let name = id.name.clone();
            errs.also(self.expand_label(label_ast));
            self.env.begin_named_scope(name);
        } else {
            self.env.begin_unlabeled_scope();
            errs.also(self.predeclare_statements(&scope_ast.body));
        }
        errs.also(self.expand_statements(scope_ast.body));
        self.env.end_scope();
        errs.result()
    }

    fn expand_repeat(&mut self, repeat_ast: AsmRepeatAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let expr_span = repeat_ast.expression.span;
        let expr_loc = self.env.make_loc(repeat_ast.expression.span);
        let (_, expr_type, expr_static) =
            errs.with(self.env.typecheck_expression(repeat_ast.expression));
        let (item_type, iterator) =
            errs.with(typecheck_iterator(expr_loc, &expr_type, expr_static));
        for value in iterator {
            self.env.begin_unlabeled_scope();
            if let Some(lvalue_ast) = &repeat_ast.lvalue {
                let mut declare_env = AsmDeclareEnv {
                    env: &mut self.env,
                    variables: &mut self.variables,
                };
                errs.also(declare_env.declare_lvalue(
                    lvalue_ast.clone(),
                    expr_span,
                    &expr_type,
                    item_type,
                    (DeclarationKind::Let, AsmDeclValue::Static(value)),
                ));
            }
            errs.also(self.predeclare_statements(&repeat_ast.body));
            errs.also(self.expand_statements(repeat_ast.body.clone()));
            self.env.end_scope();
        }
        errs.result()
    }

    fn expand_reserve(&mut self, reserve_ast: AsmReserveAst) -> AsmResult<()> {
        assemble_reserve(&mut self.env, reserve_ast)
    }

    fn expand_chunk(&mut self, chunk_ast: AsmChunkAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let kind = chunk_ast.kind;
        errs.also(validate_chunk_location(
            &self.env,
            chunk_ast.directive_span,
            kind,
        ));
        let section_name_loc = self.env.make_loc(chunk_ast.section_name.span);
        let section_name: Option<Rc<str>> = errs
            .ok(typecheck_static_dir_expr_as(
                &self.env,
                (kind.directive(), "name"),
                chunk_ast.section_name,
                ExprType::String,
            ))
            .map(|value| value.unwrap_str());
        let attrs =
            errs.with(AsmChunkAttrs::build(&self.env, kind, chunk_ast.attrs));
        let chunk_index = self.next_chunk_index;
        self.next_chunk_index += 1;
        self.env.begin_chunk(
            chunk_index,
            kind,
            attrs.start,
            attrs.arch,
            attrs.charmap,
            attrs.fill,
        );
        errs.also(self.expand_statements(chunk_ast.body));
        let chunk_env = self.env.end_chunk();
        // TODO: error if size is too large
        let size = Size::try_from(chunk_env.total_size()).unwrap();
        let finished_chunk = chunk_env.finish();
        if let Some(section_name) = section_name {
            let chunk = ObjChunk {
                section_name,
                section_name_loc,
                data: finished_chunk.data,
                size,
                start: attrs.start,
                align: attrs.align.unwrap_or_default(),
                within: attrs.within,
                fill: attrs.fill,
                symbols: finished_chunk.symbols,
                patches: finished_chunk.patches,
            };
            debug_assert!(!self.chunks.contains_key(&chunk_index));
            self.chunks.insert(chunk_index, chunk);
        }
        errs.result()
    }

    fn expand_struct(&mut self, struct_ast: AsmStructAst) -> AsmResult<()> {
        define_struct(&mut self.env, struct_ast)
    }

    fn expand_use(&mut self, use_ast: AsmUseAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let is_at_top_level = self.env.is_at_top_level();
        if !is_at_top_level {
            errs.push(AsmError::DirectiveNotAtTopLevel {
                directive: AsmUseAst::DIRECTIVE,
                loc: self.env.make_loc(use_ast.directive_span),
            });
        }
        let path_span = use_ast.path.span;
        if let Some(path) = errs.ok(typecheck_static_path_expr(
            &self.env,
            AsmUseAst::DIRECTIVE,
            use_ast.path,
        )) && is_at_top_level
        {
            // TODO: skip if we've already used this path
            match self.cache.fetch_or_get_cached_utf8(&path) {
                Ok(source_code) => {
                    let context = Rc::new(ObjSrcContext {
                        path,
                        parent: ObjSrcParent::Use(ObjSrcLoc {
                            span: path_span,
                            context: self.env.current_src_context(),
                        }),
                    });
                    self.env.push_src_context(context);
                    if let Some(module) =
                        errs.ok(self.env.parse_source(source_code))
                        && self.env.is_at_top_level()
                    {
                        errs.also(self.predeclare_module(&module));
                        errs.also(self.expand_module(module));
                    }
                    self.env.pop_src_context();
                }
                Err(error) => {
                    errs.push(AsmError::SrcCacheError {
                        path,
                        path_loc: self.env.make_loc(path_span),
                        error,
                    });
                }
            }
        }
        errs.result()
    }

    fn expand_with(&mut self, with_ast: AsmWithAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let attrs = errs.with(AsmWithAttrs::build(&self.env, with_ast.attrs));
        self.env.begin_with(attrs.arch, attrs.charmap, attrs.fill);
        errs.also(self.expand_statements(with_ast.body));
        self.env.end_with();
        errs.result()
    }

    fn expand_binary(&mut self, binary_ast: AsmBinaryAst) -> AsmResult<()> {
        assemble_binary(&mut self.env, self.cache, binary_ast)
    }

    fn expand_str_data(&mut self, str_data: AsmStrDataAst) -> AsmResult<()> {
        assemble_str_data(&mut self.env, str_data)
    }

    fn expand_int_data(&mut self, int_data: AsmIntDataAst) -> AsmResult<()> {
        assemble_int_data(&mut self.env, int_data)
    }

    fn expand_rel_addr(&mut self, rel_addr: AsmRelAddrAst) -> AsmResult<()> {
        assemble_rel_addr(&mut self.env, rel_addr)
    }

    fn finish(self) -> ObjFile {
        ObjFile {
            cfg: self.env.into_cfg(),
            chunks: self.chunks.into_values().collect(),
            imports: self.imports,
            variables: self.variables,
        }
    }
}

//===========================================================================//
