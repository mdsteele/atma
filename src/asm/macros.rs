use super::error::{AsmError, AsmResult};
use crate::error::{Errs, SrcSpan};
use crate::lex::{Token, TokenValue};
use crate::obj::{ObjSrcContext, ObjSrcLoc};
use crate::parse::{
    AsmAssertAst, AsmDeclareAst, AsmIntDataAst, AsmInvokeAst, AsmLabelAst,
    AsmMacroArgAst, AsmMacroAst, AsmRelAddrAst, AsmRepeatAst, AsmSetAst,
    AsmStmtAst, AsmStrDataAst, CompoundIdAst, ExprAst, ExprAstNode,
    IdentifierAst, IdentifierKind, LValueAst, LValueAstNode, Language,
    ParseResult,
};
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

//===========================================================================//

pub(super) struct MacroTable {
    // Maps from signatures to lists of definitions.  Each definition list is
    // sorted such that the _last_ matching definition is the one that should
    // be used.
    definitions: HashMap<MacroSignature, Vec<MacroDefinition>>,
}

impl MacroTable {
    pub fn new() -> MacroTable {
        MacroTable { definitions: HashMap::new() }
    }

    pub fn expand(
        &self,
        context: &Rc<ObjSrcContext>,
        arches: &[Rc<str>],
        invoke_ast: AsmInvokeAst,
    ) -> AsmResult<Vec<AsmStmtAst>> {
        let name = normalize_macro_name(&invoke_ast.id.name);
        for arch in arches {
            let signature = MacroSignature {
                arch: arch.clone(),
                name: name.clone(),
                num_args: invoke_ast.args.len(),
            };
            if let Some(definitions) = self.definitions.get(&signature) {
                for definition in definitions.iter().rev() {
                    match definition.try_expand(context, &invoke_ast.args) {
                        Err(MacroError::FailedToMatchPattern) => continue,
                        Err(MacroError::FailedToParseArguments(errors)) => {
                            return Err(errors);
                        }
                        Ok(stmts) => return Ok(stmts),
                    }
                }
            }
        }
        // TODO: Better error messages; for example, report if a macro name
        // exists, but needs a differenct pattern, or if the macro name exists
        // under a different architecture.
        let arch = arches.first().cloned().unwrap_or_default();
        Err(Errs::one(AsmError::UnmatchedMacroInvocation {
            macro_name: name,
            arch,
            invocation_loc: ObjSrcLoc {
                span: invoke_ast.id.span,
                context: context.clone(),
            },
        }))
    }

    pub fn define(
        &mut self,
        context: Rc<ObjSrcContext>,
        arch: &Rc<str>,
        reserved: &HashSet<Rc<str>>,
        macro_ast: AsmMacroAst,
    ) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        let num_args = macro_ast.params.len();
        let mut builder = errs.with(MacroBuilder::new(
            context,
            &macro_ast.id.name,
            macro_ast.params,
            reserved,
        ));
        errs.also(builder.scan_statements(&macro_ast.body));
        let Some(params) = errs.ok(builder.build()) else {
            return Err(errs);
        };
        errs.result()?;
        let definition = MacroDefinition { params, body: macro_ast.body };
        let signature = MacroSignature {
            arch: arch.clone(),
            name: normalize_macro_name(&macro_ast.id.name),
            num_args,
        };
        self.insert(signature, definition);
        Ok(())
    }

    fn insert(
        &mut self,
        signature: MacroSignature,
        definition: MacroDefinition,
    ) {
        let defs = self.definitions.entry(signature).or_default();
        defs.push(definition);
        defs.sort_by_key(MacroDefinition::specificity);
    }
}

//===========================================================================//

/// Helper type for `MacroTable::define`.
struct MacroBuilder<'a> {
    context: Rc<ObjSrcContext>,
    params: Vec<AsmMacroArgAst>,
    placeholders: HashMap<Rc<str>, PlaceholderKind>,
    reserved: &'a HashSet<Rc<str>>,
}

impl<'a> MacroBuilder<'a> {
    fn new(
        context: Rc<ObjSrcContext>,
        macro_name: &'a Rc<str>,
        params: Vec<AsmMacroArgAst>,
        reserved: &'a HashSet<Rc<str>>,
    ) -> (MacroBuilder<'a>, Errs<AsmError>) {
        let mut placeholders = HashMap::<Rc<str>, SrcSpan>::new();
        let mut errs = Errs::<AsmError>::new();
        for param in &params {
            for token in &param.tokens {
                if let TokenValue::Placeholder(name) = &token.value {
                    if let Some(&prev_span) = placeholders.get(name) {
                        errs.push(AsmError::DuplicateMacroPlaceholder {
                            macro_name: macro_name.clone(),
                            placeholder_name: name.clone(),
                            placeholder_loc: ObjSrcLoc {
                                span: token.span,
                                context: context.clone(),
                            },
                            prev_loc: ObjSrcLoc {
                                span: prev_span,
                                context: context.clone(),
                            },
                        });
                    } else {
                        placeholders.insert(name.clone(), token.span);
                    }
                }
            }
        }
        let placeholders = placeholders
            .into_keys()
            .map(|name| (name, PlaceholderKind::default()))
            .collect();
        (MacroBuilder { context, params, placeholders, reserved }, errs)
    }

    fn scan_statements(&mut self, statements: &[AsmStmtAst]) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        for stmt in statements {
            errs.also(self.scan_statement(stmt));
        }
        errs.result()
    }

    fn scan_statement(&mut self, statement: &AsmStmtAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        match statement {
            AsmStmtAst::Assert(assert) => {
                errs.also(self.scan_expression(&assert.condition));
                if let Some(message) = &assert.message {
                    errs.also(self.scan_expression(message));
                }
            }
            AsmStmtAst::Declare(declare) => {
                errs.also(self.scan_lvalue(&declare.lvalue));
                errs.also(self.scan_expression(&declare.expression));
            }
            AsmStmtAst::Import(id) => {
                errs.also(
                    self.scan_identifier(id, PlaceholderKind::Identifier),
                );
            }
            AsmStmtAst::IntData(int_data) => {
                errs.also(self.scan_expressions(&int_data.expressions));
            }
            AsmStmtAst::Invoke(invoke) => {
                errs.also(
                    self.scan_identifier(
                        &invoke.id,
                        PlaceholderKind::Identifier,
                    ),
                );
                for arg in &invoke.args {
                    for token in &arg.tokens {
                        errs.also(self.scan_token(token));
                    }
                }
            }
            AsmStmtAst::Label(AsmLabelAst::Anonymous { span: _ }) => {}
            AsmStmtAst::Label(AsmLabelAst::Named { exported: _, id }) => {
                errs.also(
                    self.scan_identifier(id, PlaceholderKind::Identifier),
                );
            }
            AsmStmtAst::RelAddr(rel_addr) => {
                errs.also(self.scan_expression(&rel_addr.dest_expr));
                errs.also(self.scan_expression(&rel_addr.base_expr));
            }
            AsmStmtAst::Repeat(repeat) => {
                if let Some(lvalue) = &repeat.lvalue {
                    errs.also(self.scan_lvalue(lvalue));
                }
                errs.also(self.scan_expression(&repeat.expression));
                errs.also(self.scan_statements(&repeat.body));
            }
            AsmStmtAst::Set(stmt) => {
                errs.also(
                    self.scan_identifier(
                        &stmt.id,
                        PlaceholderKind::Identifier,
                    ),
                );
                errs.also(self.scan_expression(&stmt.expression));
            }
            AsmStmtAst::StrData(str_data) => {
                errs.also(self.scan_expressions(&str_data.expressions));
            }
            other => todo!("scan_statement {other:?}"), // TODO
        }
        errs.result()
    }

    fn scan_expressions(&mut self, expressions: &[ExprAst]) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        for expr in expressions {
            errs.also(self.scan_expression(expr));
        }
        errs.result()
    }

    fn scan_expression(&mut self, expression: &ExprAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        match &expression.node {
            ExprAstNode::BoolLiteral(_)
            | ExprAstNode::HereLabel(_)
            | ExprAstNode::IntLiteral(_)
            | ExprAstNode::StrLiteral(_)
            | ExprAstNode::Wildcard => {}
            ExprAstNode::Identifier(compound) => {
                errs.also(
                    self.scan_compound_id(
                        compound,
                        PlaceholderKind::Expression,
                    ),
                );
            }
            ExprAstNode::UnOp(_, subexpr) => {
                errs.also(self.scan_expression(subexpr));
            }
            ExprAstNode::Apply(lhs, rhs)
            | ExprAstNode::BinOp(_, lhs, rhs)
            | ExprAstNode::Index(_, lhs, rhs) => {
                errs.also(self.scan_expression(lhs));
                errs.also(self.scan_expression(rhs));
            }
            ExprAstNode::Conditional(pred, lhs, rhs) => {
                errs.also(self.scan_expression(pred));
                errs.also(self.scan_expression(lhs));
                errs.also(self.scan_expression(rhs));
            }
            ExprAstNode::ListLiteral(items)
            | ExprAstNode::TupleLiteral(items) => {
                for item in items {
                    errs.also(self.scan_expression(item));
                }
            }
            ExprAstNode::MemoryRead(_) => unreachable!(),
        }
        errs.result()
    }

    fn scan_compound_id(
        &mut self,
        compound: &CompoundIdAst,
        mut requirement: PlaceholderKind,
    ) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        if compound.ids.len() > 1 {
            requirement.unify_with(PlaceholderKind::Identifier);
        }
        for id in &compound.ids {
            errs.also(self.scan_identifier(id, requirement));
        }
        errs.result()
    }

    fn scan_identifier(
        &mut self,
        identifier: &IdentifierAst,
        requirement: PlaceholderKind,
    ) -> AsmResult<()> {
        match identifier.kind {
            IdentifierKind::Placeholder => self.unify_placeholder(
                identifier.span,
                &identifier.name,
                requirement,
            ),
            _ => Ok(()),
        }
    }

    fn scan_lvalue(&mut self, lvalue: &LValueAst) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        match &lvalue.node {
            LValueAstNode::Index(sub, _, expr) => {
                errs.also(self.scan_lvalue(sub));
                errs.also(self.scan_expression(expr));
            }
            LValueAstNode::Memory(expr) => {
                errs.also(self.scan_expression(expr))
            }
            LValueAstNode::Tuple(items) => {
                for item in items {
                    errs.also(self.scan_lvalue(item));
                }
            }
            LValueAstNode::Variable(compound) => {
                errs.also(
                    self.scan_compound_id(compound, PlaceholderKind::LValue),
                );
            }
            LValueAstNode::Wildcard => {}
        }
        errs.result()
    }

    fn scan_token(&mut self, token: &Token) -> AsmResult<()> {
        match &token.value {
            TokenValue::Placeholder(name) => self.unify_placeholder(
                token.span,
                name,
                PlaceholderKind::default(),
            ),
            _ => Ok(()),
        }
    }

    fn unify_placeholder(
        &mut self,
        span: SrcSpan,
        name: &Rc<str>,
        requirement: PlaceholderKind,
    ) -> AsmResult<()> {
        if let Some(kind) = self.placeholders.get_mut(name) {
            kind.unify_with(requirement);
            Ok(())
        } else {
            Err(Errs::one(AsmError::UnknownMacroPlaceholder {
                name: name.clone(),
                loc: ObjSrcLoc { span, context: self.context.clone() },
            }))
        }
    }

    fn build(self) -> AsmResult<Vec<MacroParameter>> {
        let mut errs = Errs::<AsmError>::new();
        let mut params =
            Vec::<MacroParameter>::with_capacity(self.params.len());
        for param in self.params {
            let placeholders = param
                .tokens
                .iter()
                .enumerate()
                .filter_map(|(i, token)| match &token.value {
                    TokenValue::Placeholder(name) => Some((i, name)),
                    _ => None,
                })
                .collect::<Vec<(usize, &Rc<str>)>>();
            params.push(match placeholders[..] {
                [] => MacroParameter::Exact {
                    pattern: param
                        .tokens
                        .into_iter()
                        .map(|token| param_token(&token, self.reserved))
                        .collect(),
                },
                [(index, name)] => {
                    let suffix = param.tokens[(index + 1)..]
                        .iter()
                        .map(|token| param_token(token, self.reserved))
                        .collect();
                    let prefix = param.tokens[..index]
                        .iter()
                        .map(|token| param_token(token, self.reserved))
                        .collect();
                    MacroParameter::Placeholder {
                        prefix,
                        kind: self.placeholders[name],
                        name: name.clone(),
                        suffix,
                    }
                }
                _ => {
                    errs.push(AsmError::MultipleMacroPlaceholders {
                        loc: ObjSrcLoc {
                            span: param.span,
                            context: self.context.clone(),
                        },
                    });
                    continue;
                }
            });
        }
        errs.result()?;
        Ok(params)
    }
}

fn param_token(token: &Token, reserved: &HashSet<Rc<str>>) -> MacroParamToken {
    if let TokenValue::Identifier(name) = &token.value {
        let res = Rc::<str>::from(name.to_ascii_uppercase());
        if reserved.contains(&res) {
            return MacroParamToken::Reserved(res);
        }
    }
    MacroParamToken::Exact(token.value.clone())
}

//===========================================================================//

/// Helper type for `MacroBuilder`.  Describes what can be substituted for a
/// given placeholder.  More restrictive types compare greater.
#[derive(Clone, Copy, Default, Eq, Ord, PartialEq, PartialOrd)]
enum PlaceholderKind {
    /// The placeholder can be replaced with any expression.
    #[default]
    Expression,
    /// The placeholder can be replaced with any L-value.
    LValue,
    /// The placeholder must be replaced with a single identifier.
    Identifier,
}

impl PlaceholderKind {
    fn unify_with(&mut self, requirement: PlaceholderKind) {
        *self = requirement.max(*self);
    }
}

//===========================================================================//

#[derive(Clone, Hash, Eq, PartialEq)]
struct MacroSignature {
    pub arch: Rc<str>,
    pub name: Rc<str>,
    pub num_args: usize,
}

//===========================================================================//

enum MacroError {
    FailedToMatchPattern,
    FailedToParseArguments(Errs<AsmError>),
}

type MacroResult<T> = Result<T, MacroError>;

//===========================================================================//

struct MacroDefinition {
    params: Vec<MacroParameter>,
    body: Vec<AsmStmtAst>,
}

impl MacroDefinition {
    pub fn specificity(&self) -> Vec<usize> {
        self.params.iter().map(MacroParameter::specificity).collect::<Vec<_>>()
    }

    pub fn try_expand(
        &self,
        context: &Rc<ObjSrcContext>,
        args: &[AsmMacroArgAst],
    ) -> MacroResult<Vec<AsmStmtAst>> {
        let expansion =
            MacroExpansion::try_match(context, &self.params, args)?;
        Ok(expansion.expand_statements(&self.body))
    }
}

//===========================================================================//

enum MacroParameter {
    Exact {
        pattern: Vec<MacroParamToken>,
    },
    Placeholder {
        prefix: Vec<MacroParamToken>,
        kind: PlaceholderKind,
        name: Rc<str>,
        suffix: Vec<MacroParamToken>,
    },
}

impl MacroParameter {
    pub fn specificity(&self) -> usize {
        match self {
            Self::Exact { pattern } => pattern.len(),
            Self::Placeholder { prefix, suffix, .. } => {
                prefix.len() + suffix.len()
            }
        }
    }

    pub fn try_match<'a>(
        &self,
        arg: &'a AsmMacroArgAst,
    ) -> MacroResult<MacroArgument<'a>> {
        match self {
            Self::Exact { pattern } => {
                try_match_tokens(&arg.tokens, pattern)?;
                Ok(MacroArgument::Exact)
            }
            Self::Placeholder { prefix, kind, name, suffix } => {
                if arg.tokens.len() <= prefix.len() + suffix.len() {
                    return Err(MacroError::FailedToMatchPattern);
                }
                try_match_tokens(&arg.tokens[..prefix.len()], prefix)?;
                let suffix_start = arg.tokens.len() - suffix.len();
                try_match_tokens(&arg.tokens[suffix_start..], suffix)?;
                let inner_tokens = &arg.tokens[prefix.len()..suffix_start];
                Ok(MacroArgument::Placeholder {
                    kind: *kind,
                    name: name.clone(),
                    tokens: inner_tokens,
                })
            }
        }
    }
}

fn try_match_tokens(
    tokens: &[Token],
    pattern: &[MacroParamToken],
) -> MacroResult<()> {
    if tokens.len() != pattern.len() {
        return Err(MacroError::FailedToMatchPattern);
    }
    for (token, pat) in tokens.iter().zip(pattern.iter()) {
        if !pat.matches(token) {
            return Err(MacroError::FailedToMatchPattern);
        }
    }
    Ok(())
}

//===========================================================================//

/// A specification, as part of macro definition parameter, for a matching a
/// single token in an argument in a macro invocation.
enum MacroParamToken {
    /// The token must have exactly the specified value.
    Exact(TokenValue),
    /// The token must be an identifier that matches the specified reserved
    /// name case-insensitively.
    Reserved(Rc<str>),
}

impl MacroParamToken {
    pub fn matches(&self, token: &Token) -> bool {
        match self {
            MacroParamToken::Exact(value) => &token.value == value,
            MacroParamToken::Reserved(res) => match &token.value {
                TokenValue::Identifier(name) => {
                    **res == *name.to_ascii_uppercase()
                }
                _ => false,
            },
        }
    }
}

//===========================================================================//

/// One argument to a macro invocation, after it has been matched against the
/// corresponding parameter of the macro definition.
enum MacroArgument<'a> {
    Exact,
    Placeholder { kind: PlaceholderKind, name: Rc<str>, tokens: &'a [Token] },
}

//===========================================================================//

enum MacroSubstitution<'a> {
    Expression(&'a [Token], ExprAst),
    LValue(&'a [Token], LValueAst),
    Identifier(&'a [Token], IdentifierAst),
}

impl<'a> MacroSubstitution<'a> {
    fn parse_tokens(
        kind: PlaceholderKind,
        tokens: &'a [Token],
    ) -> ParseResult<Self> {
        match kind {
            PlaceholderKind::Expression => {
                let expr = ExprAst::parse(tokens, Language::Assembly)?;
                Ok(MacroSubstitution::Expression(tokens, expr))
            }
            PlaceholderKind::LValue => {
                let lvalue = LValueAst::parse(tokens)?;
                Ok(MacroSubstitution::LValue(tokens, lvalue))
            }
            PlaceholderKind::Identifier => {
                let id = IdentifierAst::parse(tokens)?;
                Ok(MacroSubstitution::Identifier(tokens, id))
            }
        }
    }

    fn tokens(&self) -> &[Token] {
        match self {
            MacroSubstitution::Expression(tokens, _) => tokens,
            MacroSubstitution::LValue(tokens, _) => tokens,
            MacroSubstitution::Identifier(tokens, _) => tokens,
        }
    }

    fn unwrap_expression(&self) -> ExprAst {
        match self {
            MacroSubstitution::Expression(_, expr) => expr.clone(),
            MacroSubstitution::LValue(_, lvalue) => into_rvalue(lvalue),
            MacroSubstitution::Identifier(_, id) => ExprAst {
                span: id.span,
                node: ExprAstNode::Identifier(CompoundIdAst::new(vec![
                    id.clone(),
                ])),
            },
        }
    }

    fn unwrap_lvalue(&self) -> LValueAst {
        match self {
            MacroSubstitution::LValue(_, lvalue) => lvalue.clone(),
            MacroSubstitution::Identifier(_, id) => LValueAst {
                span: id.span,
                node: LValueAstNode::Variable(CompoundIdAst::new(vec![
                    id.clone(),
                ])),
            },
            _ => panic!("unwrap_lvalue"),
        }
    }

    fn unwrap_identifier(&self) -> IdentifierAst {
        match self {
            MacroSubstitution::Identifier(_, id) => id.clone(),
            _ => panic!("unwrap_identifier"),
        }
    }
}

fn into_rvalue(lvalue_ast: &LValueAst) -> ExprAst {
    let node = match &lvalue_ast.node {
        LValueAstNode::Index(sub, bracket_span, expr) => ExprAstNode::Index(
            *bracket_span,
            Box::new(into_rvalue(sub)),
            Box::new(expr.clone()),
        ),
        LValueAstNode::Memory(expr) => {
            ExprAstNode::MemoryRead(Box::new(expr.clone()))
        }
        LValueAstNode::Tuple(items) => {
            ExprAstNode::TupleLiteral(items.iter().map(into_rvalue).collect())
        }
        LValueAstNode::Variable(compound) => {
            ExprAstNode::Identifier(compound.clone())
        }
        LValueAstNode::Wildcard => ExprAstNode::Wildcard,
    };
    ExprAst { span: lvalue_ast.span, node }
}

//===========================================================================//

struct MacroExpansion<'a> {
    subs: HashMap<Rc<str>, MacroSubstitution<'a>>,
}

impl<'a> MacroExpansion<'a> {
    fn try_match(
        context: &Rc<ObjSrcContext>,
        params: &[MacroParameter],
        args: &'a [AsmMacroArgAst],
    ) -> MacroResult<Self> {
        if args.len() != params.len() {
            return Err(MacroError::FailedToMatchPattern);
        }
        let matched = args
            .iter()
            .zip(params.iter())
            .map(|(arg, param)| param.try_match(arg))
            .collect::<MacroResult<Vec<MacroArgument>>>()?;
        let mut subs = HashMap::<Rc<str>, MacroSubstitution>::new();
        let mut errs = Errs::<AsmError>::new();
        for macro_arg in matched {
            match macro_arg {
                MacroArgument::Exact => {}
                MacroArgument::Placeholder { kind, name, tokens } => {
                    if let Some(sub) =
                        errs.ok(MacroSubstitution::parse_tokens(kind, tokens)
                            .map_err(|errs| {
                                errs.map(|error| AsmError::ParseError {
                                    context: context.clone(),
                                    error,
                                })
                            }))
                    {
                        subs.insert(name, sub);
                    }
                }
            }
        }
        if errs.is_empty() {
            Ok(MacroExpansion { subs })
        } else {
            Err(MacroError::FailedToParseArguments(errs))
        }
    }

    fn expand_statements(&self, statements: &[AsmStmtAst]) -> Vec<AsmStmtAst> {
        statements.iter().map(|stmt| self.expand_statement(stmt)).collect()
    }

    fn expand_statement(&self, statement: &AsmStmtAst) -> AsmStmtAst {
        match statement {
            AsmStmtAst::Assert(assert) => AsmStmtAst::Assert(AsmAssertAst {
                directive_span: assert.directive_span,
                condition: self.expand_expression(&assert.condition),
                message: assert
                    .message
                    .as_ref()
                    .map(|expr| self.expand_expression(expr)),
            }),
            AsmStmtAst::Declare(declare) => {
                AsmStmtAst::Declare(AsmDeclareAst {
                    kind: declare.kind,
                    lvalue: self.expand_lvalue(&declare.lvalue),
                    expression: self.expand_expression(&declare.expression),
                })
            }
            AsmStmtAst::Import(id) => {
                AsmStmtAst::Import(self.expand_identifier(id))
            }
            AsmStmtAst::IntData(int_data) => {
                AsmStmtAst::IntData(AsmIntDataAst {
                    directive_span: int_data.directive_span,
                    int_type: int_data.int_type,
                    expressions: self
                        .expand_expressions(&int_data.expressions),
                })
            }
            AsmStmtAst::Invoke(invoke) => AsmStmtAst::Invoke(AsmInvokeAst {
                id: self.expand_identifier(&invoke.id),
                args: self.expand_macro_args(&invoke.args),
            }),
            &AsmStmtAst::Label(AsmLabelAst::Anonymous { span }) => {
                AsmStmtAst::Label(AsmLabelAst::Anonymous { span })
            }
            AsmStmtAst::Label(AsmLabelAst::Named { exported, id }) => {
                AsmStmtAst::Label(AsmLabelAst::Named {
                    exported: *exported,
                    id: self.expand_identifier(id),
                })
            }
            AsmStmtAst::RelAddr(rel_addr) => {
                AsmStmtAst::RelAddr(AsmRelAddrAst {
                    directive_span: rel_addr.directive_span,
                    rel_type: rel_addr.rel_type,
                    dest_expr: self.expand_expression(&rel_addr.dest_expr),
                    base_expr: self.expand_expression(&rel_addr.base_expr),
                })
            }
            AsmStmtAst::Repeat(repeat) => AsmStmtAst::Repeat(AsmRepeatAst {
                lvalue: repeat
                    .lvalue
                    .as_ref()
                    .map(|lvalue| self.expand_lvalue(lvalue)),
                expression: self.expand_expression(&repeat.expression),
                body: self.expand_statements(&repeat.body),
            }),
            AsmStmtAst::Set(declare) => AsmStmtAst::Set(AsmSetAst {
                id: self.expand_identifier(&declare.id),
                expression: self.expand_expression(&declare.expression),
            }),
            AsmStmtAst::StrData(str_data) => {
                AsmStmtAst::StrData(AsmStrDataAst {
                    directive_span: str_data.directive_span,
                    str_type: str_data.str_type,
                    expressions: self
                        .expand_expressions(&str_data.expressions),
                })
            }
            other => todo!("macro expand {other:?}"), // TODO
        }
    }

    fn expand_expressions(&self, expressions: &[ExprAst]) -> Vec<ExprAst> {
        expressions.iter().map(|expr| self.expand_expression(expr)).collect()
    }

    fn expand_expression(&self, expression: &ExprAst) -> ExprAst {
        match &expression.node {
            ExprAstNode::Apply(lhs, rhs) => ExprAst {
                span: expression.span,
                node: ExprAstNode::Apply(
                    Box::from(self.expand_expression(lhs)),
                    Box::from(self.expand_expression(rhs)),
                ),
            },
            ExprAstNode::BinOp(op, lhs, rhs) => ExprAst {
                span: expression.span,
                node: ExprAstNode::BinOp(
                    *op,
                    Box::from(self.expand_expression(lhs)),
                    Box::from(self.expand_expression(rhs)),
                ),
            },
            ExprAstNode::BoolLiteral(_)
            | ExprAstNode::HereLabel(_)
            | ExprAstNode::IntLiteral(_)
            | ExprAstNode::StrLiteral(_)
            | ExprAstNode::Wildcard => expression.clone(),
            ExprAstNode::Conditional(pred, lhs, rhs) => ExprAst {
                span: expression.span,
                node: ExprAstNode::Conditional(
                    Box::from(self.expand_expression(pred)),
                    Box::from(self.expand_expression(lhs)),
                    Box::from(self.expand_expression(rhs)),
                ),
            },
            ExprAstNode::Identifier(compound) => {
                if compound.ids.len() == 1
                    && compound.ids[0].kind == IdentifierKind::Placeholder
                    && let Some(substitution) =
                        self.subs.get(&compound.ids[0].name)
                {
                    substitution.unwrap_expression()
                } else {
                    ExprAst {
                        span: expression.span,
                        node: ExprAstNode::Identifier(
                            self.expand_compound_id(compound),
                        ),
                    }
                }
            }
            ExprAstNode::Index(index_span, lhs, rhs) => ExprAst {
                span: expression.span,
                node: ExprAstNode::Index(
                    *index_span,
                    Box::from(self.expand_expression(lhs)),
                    Box::from(self.expand_expression(rhs)),
                ),
            },
            ExprAstNode::ListLiteral(exprs) => ExprAst {
                span: expression.span,
                node: ExprAstNode::ListLiteral(self.expand_expressions(exprs)),
            },
            ExprAstNode::MemoryRead(_) => unreachable!(),
            ExprAstNode::TupleLiteral(exprs) => ExprAst {
                span: expression.span,
                node: ExprAstNode::TupleLiteral(
                    self.expand_expressions(exprs),
                ),
            },
            ExprAstNode::UnOp(op, subexpr) => ExprAst {
                span: expression.span,
                node: ExprAstNode::UnOp(
                    *op,
                    Box::from(self.expand_expression(subexpr)),
                ),
            },
        }
    }

    fn expand_lvalue(&self, lvalue: &LValueAst) -> LValueAst {
        match &lvalue.node {
            LValueAstNode::Index(sub, bracket_span, expr) => LValueAst {
                span: lvalue.span,
                node: LValueAstNode::Index(
                    Box::new(self.expand_lvalue(sub)),
                    *bracket_span,
                    self.expand_expression(expr),
                ),
            },
            LValueAstNode::Memory(expr) => LValueAst {
                span: lvalue.span,
                node: LValueAstNode::Memory(self.expand_expression(expr)),
            },
            LValueAstNode::Tuple(items) => LValueAst {
                span: lvalue.span,
                node: LValueAstNode::Tuple(
                    items
                        .iter()
                        .map(|item| self.expand_lvalue(item))
                        .collect(),
                ),
            },
            LValueAstNode::Variable(compound) => {
                if compound.ids.len() == 1
                    && compound.ids[0].kind == IdentifierKind::Placeholder
                    && let Some(substitution) =
                        self.subs.get(&compound.ids[0].name)
                {
                    substitution.unwrap_lvalue()
                } else {
                    LValueAst {
                        span: lvalue.span,
                        node: LValueAstNode::Variable(
                            self.expand_compound_id(compound),
                        ),
                    }
                }
            }
            LValueAstNode::Wildcard => {
                LValueAst { span: lvalue.span, node: LValueAstNode::Wildcard }
            }
        }
    }

    fn expand_macro_args(
        &self,
        args: &[AsmMacroArgAst],
    ) -> Vec<AsmMacroArgAst> {
        args.iter().map(|arg| self.expand_macro_arg(arg)).collect()
    }

    fn expand_macro_arg(&self, arg: &AsmMacroArgAst) -> AsmMacroArgAst {
        let mut tokens = Vec::<Token>::new();
        for token in &arg.tokens {
            match &token.value {
                TokenValue::Placeholder(name)
                    if let Some(sub) = self.subs.get(name) =>
                {
                    tokens.extend(sub.tokens().iter().cloned());
                }
                _ => tokens.push(token.clone()),
            }
        }
        AsmMacroArgAst { span: arg.span, tokens }
    }

    fn expand_compound_id(&self, compound: &CompoundIdAst) -> CompoundIdAst {
        CompoundIdAst::new(
            compound.ids.iter().map(|id| self.expand_identifier(id)).collect(),
        )
    }

    fn expand_identifier(&self, identifier: &IdentifierAst) -> IdentifierAst {
        if let Some(substitution) = self.subs.get(&identifier.name) {
            substitution.unwrap_identifier()
        } else {
            identifier.clone()
        }
    }
}

//===========================================================================//

fn normalize_macro_name(name: &Rc<str>) -> Rc<str> {
    if name.chars().all(|ch| ch.is_ascii_uppercase()) {
        name.clone()
    } else {
        Rc::<str>::from(name.to_ascii_uppercase())
    }
}

//===========================================================================//
