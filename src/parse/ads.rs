//! Facilities for parsing Atma Debugger Script.

use super::atom::{
    AtmaParser, Language, keyword, linebreak, parse_tokens, symbol, tokenize,
};
use super::error::ParseResult;
use super::expr::ExprAst;
use super::id::DeclarationKind;
use super::lvalue::{AssignOpAst, LValueAst};
use crate::lex::{Token, TokenValue};
use chumsky::{self, IterParser, Parser};

//===========================================================================//

/// The abstract syntax tree for an entire Atma Debugger Script module.
pub struct AdsModuleAst {
    /// The statements in this module.
    pub statements: Vec<AdsStmtAst>,
}

impl AdsModuleAst {
    /// Reads the abstract syntax tree for an Atma Debugger Script module from
    /// a file.
    pub fn parse_source(source: &str) -> ParseResult<Self> {
        let tokens = tokenize(source)?;
        Self::parse(&tokens)
    }

    /// Parses a sequence of tokens into an Atma Debugger Script module.
    pub fn parse(tokens: &[Token]) -> ParseResult<Self> {
        parse_tokens(Self::parser(), tokens)
    }

    fn parser<'a>() -> impl AtmaParser<'a, Self> {
        symbol(TokenValue::Linebreak)
            .repeated()
            .ignore_then(AdsStmtAst::parser().repeated().collect::<Vec<_>>())
            .map(|statements| AdsModuleAst { statements })
            .with_ctx(Language::Debugger)
    }
}

//===========================================================================//

/// The abstract syntax tree for one statement in an Atma Debugger Script
/// module.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum AdsStmtAst {
    /// Exits the script (with an optional error message) if the condition
    /// isn't met.
    Assert(ExprAst, Option<ExprAst>),
    /// Declares a constant or variable.
    Declare(DeclarationKind, LValueAst, ExprAst),
    /// Exits the script with an error message.
    Error(ExprAst),
    /// Exits the script sucessfully.
    Exit,
    /// Executes the loop once for each value in the sequence.
    For(LValueAst, ExprAst, Vec<AdsStmtAst>),
    /// Executes the first block if the expression is true, the second block
    /// otherwise.
    If(ExprAst, Vec<AdsStmtAst>, Vec<AdsStmtAst>),
    /// Prints the value of an expression.
    Print(ExprAst),
    /// A no-op statement.
    Relax,
    /// Runs the simulated processor indefinitely.
    Run,
    /// Runs the simulated processor until the specified breakpoint is reached.
    RunUntil(BreakpointAst),
    /// Updates a variable.
    Set(LValueAst, AssignOpAst, ExprAst),
    /// Steps the simulated processor forward by one instruction.
    Step,
    /// Loads another ADS source file.
    Use(ExprAst),
    /// Sets up a breakpoint handler.
    When(BreakpointAst, Vec<AdsStmtAst>),
    /// Loops until the expression is false.
    While(ExprAst, Vec<AdsStmtAst>),
    /// Switches to another processor.
    With(ExprAst, Option<Vec<AdsStmtAst>>),
}

impl AdsStmtAst {
    fn parser<'a>() -> impl AtmaParser<'a, Self> {
        chumsky::prelude::recursive(|statement| {
            let stmt_block = symbol(TokenValue::BraceOpen)
                .ignore_then(linebreak())
                .ignore_then(statement.repeated().collect::<Vec<_>>())
                .then_ignore(symbol(TokenValue::BraceClose));
            let for_statement = keyword("for")
                .ignore_then(LValueAst::parser())
                .then_ignore(symbol(TokenValue::ArrowLeft))
                .then(ExprAst::parser())
                .then(stmt_block.clone())
                .then_ignore(linebreak())
                .map(|((var, seq), block)| AdsStmtAst::For(var, seq, block));
            let if_statement = keyword("if")
                .ignore_then(ExprAst::parser())
                .then(stmt_block.clone())
                .then(keyword("else").ignore_then(stmt_block.clone()).or_not())
                .then_ignore(linebreak())
                .map(|((p, t), e)| {
                    AdsStmtAst::If(p, t, e.unwrap_or_else(Vec::new))
                });
            let when_statement = keyword("when")
                .ignore_then(BreakpointAst::parser())
                .then(stmt_block.clone())
                .then_ignore(linebreak())
                .map(|(cond, block)| AdsStmtAst::When(cond, block));
            let while_statement = keyword("while")
                .ignore_then(ExprAst::parser())
                .then(stmt_block.clone())
                .then_ignore(linebreak())
                .map(|(pred, block)| AdsStmtAst::While(pred, block));
            let with_statement = keyword("with")
                .ignore_then(ExprAst::parser())
                .then(stmt_block.clone().or_not())
                .then_ignore(linebreak())
                .map(|(proc, block)| AdsStmtAst::With(proc, block));
            chumsky::prelude::choice((
                assert_statement(),
                declare_statement(),
                error_statement(),
                exit_statement(),
                for_statement,
                if_statement,
                print_statement(),
                relax_statement(),
                run_statement(),
                run_until_statement(),
                set_statement(),
                step_statement(),
                use_statement(),
                when_statement,
                while_statement,
                with_statement,
            ))
        })
    }
}

//===========================================================================//

/// The abstract syntax tree for a breakpoint condition in an Atma Debugger
/// Script program.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum BreakpointAst {
    /// Triggers when the PC is at the specified label or address.
    Pc(ExprAst),
    /// Triggers when the processor tries to read a byte from the specified
    /// label or address.
    Read(ExprAst),
    /// Triggers when the processor tries to write a byte to the specified
    /// label or address.
    Write(ExprAst),
}

impl BreakpointAst {
    pub(super) fn parser<'a>() -> impl AtmaParser<'a, Self> {
        chumsky::prelude::choice((
            keyword("at")
                .ignore_then(ExprAst::parser())
                .map(BreakpointAst::Pc),
            keyword("read")
                .ignore_then(ExprAst::parser())
                .map(BreakpointAst::Read),
            keyword("write")
                .ignore_then(ExprAst::parser())
                .map(BreakpointAst::Write),
        ))
    }
}

//===========================================================================//

fn assert_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("assert")
        .ignore_then(ExprAst::parser())
        .then(
            symbol(TokenValue::Comma).ignore_then(ExprAst::parser()).or_not(),
        )
        .then_ignore(linebreak())
        .map(|(predicate, message)| AdsStmtAst::Assert(predicate, message))
}

fn declare_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    chumsky::prelude::choice((
        keyword("let").to(DeclarationKind::Let),
        keyword("var").to(DeclarationKind::Var),
    ))
    .then(LValueAst::parser())
    .then_ignore(symbol(TokenValue::Equals))
    .then(ExprAst::parser())
    .then_ignore(linebreak())
    .map(|((kind, id), expr)| AdsStmtAst::Declare(kind, id, expr))
}

fn error_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("error")
        .ignore_then(ExprAst::parser())
        .then_ignore(linebreak())
        .map(AdsStmtAst::Error)
}

fn exit_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("exit").ignore_then(linebreak()).to(AdsStmtAst::Exit)
}

fn print_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("print")
        .ignore_then(ExprAst::parser())
        .then_ignore(linebreak())
        .map(AdsStmtAst::Print)
}

fn relax_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("relax").ignore_then(linebreak()).to(AdsStmtAst::Relax)
}

fn run_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("run").ignore_then(linebreak()).to(AdsStmtAst::Run)
}

fn run_until_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("run")
        .ignore_then(keyword("until"))
        .ignore_then(BreakpointAst::parser())
        .then_ignore(linebreak())
        .map(AdsStmtAst::RunUntil)
}

fn set_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("set")
        .ignore_then(LValueAst::parser())
        .then(AssignOpAst::parser())
        .then(ExprAst::parser())
        .then_ignore(linebreak())
        .map(|((lvalue, op), expr)| AdsStmtAst::Set(lvalue, op, expr))
}

fn step_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("step").ignore_then(linebreak()).to(AdsStmtAst::Step)
}

fn use_statement<'a>() -> impl AtmaParser<'a, AdsStmtAst> {
    keyword("use")
        .ignore_then(ExprAst::parser())
        .then_ignore(linebreak())
        .map(AdsStmtAst::Use)
}

//===========================================================================//

#[cfg(test)]
mod tests {
    use super::{AdsModuleAst, AdsStmtAst};
    use crate::error::SrcSpan;
    use crate::parse::{
        CompoundIdAst, DeclarationKind, ExprAst, ExprAstNode, IdentifierAst,
        IdentifierKind, LValueAst, LValueAstNode,
    };
    use num_bigint::BigInt;
    use std::rc::Rc;

    fn read_statements(input: &str) -> Vec<AdsStmtAst> {
        AdsModuleAst::parse_source(input).unwrap().statements
    }

    #[test]
    fn empty_input() {
        assert_eq!(read_statements(""), vec![]);
    }

    #[test]
    fn extra_linebreaks() {
        assert_eq!(
            read_statements(
                "relax  ; just rest\n\
                  \n\n\
                  exit  ; OK, all done!\n"
            ),
            vec![AdsStmtAst::Relax, AdsStmtAst::Exit]
        );
    }

    #[test]
    fn leading_linebreak() {
        assert_eq!(read_statements("\nrelax\n"), vec![AdsStmtAst::Relax]);
    }

    #[test]
    fn exit_statement() {
        assert_eq!(read_statements("exit\n"), vec![AdsStmtAst::Exit]);
    }

    #[test]
    fn let_statement() {
        assert_eq!(
            read_statements("let foo = 42\n"),
            vec![AdsStmtAst::Declare(
                DeclarationKind::Let,
                LValueAst {
                    span: SrcSpan::from_byte_range(4..7),
                    node: LValueAstNode::Variable(CompoundIdAst::new(vec![
                        IdentifierAst {
                            span: SrcSpan::from_byte_range(4..7),
                            name: Rc::from("foo"),
                            kind: IdentifierKind::Standard,
                        }
                    ])),
                },
                ExprAst {
                    span: SrcSpan::from_byte_range(10..12),
                    node: ExprAstNode::IntLiteral(BigInt::from(42)),
                },
            )]
        );
    }

    #[test]
    fn print_statement() {
        assert_eq!(
            read_statements("print 42\n"),
            vec![AdsStmtAst::Print(ExprAst {
                span: SrcSpan::from_byte_range(6..8),
                node: ExprAstNode::IntLiteral(BigInt::from(42))
            })]
        );
    }

    #[test]
    fn relax_statement() {
        assert_eq!(read_statements("relax\n"), vec![AdsStmtAst::Relax]);
    }
}

//===========================================================================//
