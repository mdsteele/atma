//! Facilities for parsing expressions.

use super::atom::{
    AtmaParser, Language, dollar_minus, dollar_plus, parse_tokens, symbol,
};
use super::error::ParseResult;
use super::id::CompoundIdAst;
use crate::error::SrcSpan;
use crate::lex::{Token, TokenValue};
use chumsky::{self, ConfigParser, IterParser, Parser, pratt};
use num_bigint::BigInt;
use std::num::NonZero;
use std::rc::Rc;

//===========================================================================//

// The binding power of various classes of operators:
const BIND_LOGICAL_OR: u16 = 1;
const BIND_LOGICAL_XOR: u16 = 2;
const BIND_LOGICAL_AND: u16 = 3;
const BIND_COMPARISON: u16 = 4;
const BIND_BITWISE_OR: u16 = 5;
const BIND_BITWISE_XOR: u16 = 6;
const BIND_BITWISE_AND: u16 = 7;
const BIND_BIT_SHIFT: u16 = 8;
const BIND_ADDITIVE: u16 = 9;
const BIND_MULTIPLICATIVE: u16 = 10;
const BIND_UNARY_PREFIX: u16 = 11;
const BIND_EXPONENTIATE: u16 = 12;

//===========================================================================//

/// A kind of "here" label.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum HereLabelKind {
    /// Refers to an upcoming anonymous label in the current scope.
    AnonNext(NonZero<usize>),
    /// Refers to a previous anonymous label in the current scope.
    AnonPrev(NonZero<usize>),
    // TODO: StmtEnd (`$>`)
    /// Refers to the start of the current statement.
    StmtStart,
    // TODO: ZoneEnd (`$v`)
    /// Refers to the start of the current zone (that is, the start of the
    /// current scope, or the start of the current chunk, whichever is closer).
    ZoneStart,
}

impl HereLabelKind {
    pub(super) fn parser<'a>() -> impl AtmaParser<'a, (SrcSpan, Self)> {
        chumsky::prelude::choice((
            dollar_plus()
                .map(|(span, count)| (span, HereLabelKind::AnonNext(count))),
            dollar_minus()
                .map(|(span, count)| (span, HereLabelKind::AnonPrev(count))),
            symbol(TokenValue::DollarLeft)
                .map(|token| (token.span, HereLabelKind::StmtStart)),
            symbol(TokenValue::DollarUp)
                .map(|token| (token.span, HereLabelKind::ZoneStart)),
        ))
    }
}

//===========================================================================//

/// A unary operation on an expression in an abstract syntax tree.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
// TODO: rename this to UnOpKind, and add UnOpAst with span/kind fields
pub enum UnOpAst {
    /// Address of label.
    AddrOf,
    /// Bitwise NOT.
    BitNot,
    /// Length of list.
    Length,
    /// Logical NOT.
    LogicNot,
    /// Negation.
    Negate,
    /// Unary plus.
    Plus,
    /// Label with address.
    WithAddr,
}

impl UnOpAst {
    /// Specifies the verb to use when describing how this operator acts on a
    /// subexpression.
    pub(crate) fn verb(self) -> &'static str {
        match self {
            UnOpAst::AddrOf => "take address of",
            UnOpAst::BitNot => "bitwise-NOT",
            UnOpAst::Length => "get length of",
            UnOpAst::LogicNot => "logical-NOT",
            UnOpAst::Negate => "negate",
            UnOpAst::Plus => "unary-plus",
            UnOpAst::WithAddr => "make label address from",
        }
    }
}

//===========================================================================//

/// A binary operation between two expressions in an abstract syntax tree.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
// TODO: rename this to BinOpKind, and add BinOpAst with span/kind fields
pub enum BinOpAst {
    /// Addition.
    Add,
    /// Bitwise AND.
    BitAnd,
    /// Bitwise OR.
    BitOr,
    /// Bitwise XOR.
    BitXor,
    /// Byte selection.
    Byte,
    /// "Equals" comparison.
    CmpEq,
    /// "Greater-than-or-equal-to" comparison.
    CmpGe,
    /// "Greater-than" comparison.
    CmpGt,
    /// "Less-than-or-equal-to" comparison.
    CmpLe,
    /// "Less-than" comparison.
    CmpLt,
    /// "Not-equals" comparison.
    CmpNe,
    /// Concatenation.
    Concat,
    /// Division.
    Div,
    /// String interpolation.
    Interp,
    /// Exponentiation.
    Pow,
    /// Logical (short-circuiting) AND.
    LogicAnd,
    /// Logical (short-circuiting) OR.
    LogicOr,
    /// Logical XOR.
    LogicXor,
    /// Modulo.
    Mod,
    /// Multiplication.
    Mul,
    /// Bit-shift left.
    Shl,
    /// Bit-shift right.
    Shr,
    /// Subtraction.
    Sub,
    /// Word selection.
    Word,
}

impl BinOpAst {
    /// Specifies the formatting to use when describing how this operator
    /// relates two subexpressions, returning a `(verb, conj, rev)` triple.  If
    /// the returned `rev` boolean is false, then this specifies the phrasing
    /// "verb LHS conj RHS", e.g. "divide LHS by RHS".  If the returned `rev`
    /// boolean is true, then this instead specifies the phrasing "verb RHS
    /// conj LHS", e.g. "subtract RHS from LHS".
    pub(crate) fn verb_conj_rev(self) -> (&'static str, &'static str, bool) {
        match self {
            BinOpAst::Add => ("add", "to", true),
            BinOpAst::BitAnd => ("bitwise-AND", "with", false),
            BinOpAst::BitOr => ("bitwise-OR", "with", false),
            BinOpAst::BitXor => ("bitwise-XOR", "with", false),
            BinOpAst::Byte => ("byte-select", "by", false),
            BinOpAst::CmpEq | BinOpAst::CmpNe => ("equate", "with", false),
            BinOpAst::CmpGe
            | BinOpAst::CmpGt
            | BinOpAst::CmpLe
            | BinOpAst::CmpLt => ("order", "against", false),
            BinOpAst::Concat => ("concatenate", "with", false),
            BinOpAst::Div => ("divide", "by", false),
            BinOpAst::LogicAnd => ("logical-AND", "with", false),
            BinOpAst::LogicOr => ("logical-OR", "with", false),
            BinOpAst::LogicXor => ("logical-XOR", "with", false),
            BinOpAst::Interp => ("interpolate", "into", true),
            BinOpAst::Mod => ("modulo", "by", false),
            BinOpAst::Mul => ("multiply", "by", false),
            BinOpAst::Pow => ("exponentiate", "by", false),
            BinOpAst::Shl | BinOpAst::Shr => ("shift", "by", false),
            BinOpAst::Sub => ("subtract", "from", true),
            BinOpAst::Word => ("word-select", "by", false),
        }
    }
}

//===========================================================================//

/// The abstract syntax tree for an expression.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ExprAst {
    /// The location in the source code where this expression appears.
    pub span: SrcSpan,
    /// The contents of this expression.
    pub node: ExprAstNode,
}

impl ExprAst {
    /// Parses a sequence of tokens into an expression abstract syntax tree.
    pub fn parse(tokens: &[Token], language: Language) -> ParseResult<Self> {
        parse_tokens(Self::parser().with_ctx(language), tokens)
    }

    pub(super) fn parser<'a>() -> impl AtmaParser<'a, Self> {
        chumsky::prelude::recursive(|expr| {
            let parenthesized_expr = chumsky::prelude::group((
                symbol(TokenValue::ParenOpen),
                expr.clone()
                    .separated_by(symbol(TokenValue::Comma))
                    .collect::<Vec<_>>(),
                symbol(TokenValue::ParenClose),
            ))
            .map(
                |(open, mut asts, close): (Token, Vec<ExprAst>, Token)| {
                    ExprAst {
                        span: open.span.merged_with(close.span),
                        node: if asts.len() == 1 {
                            asts.pop().unwrap().node
                        } else {
                            ExprAstNode::TupleLiteral(asts)
                        },
                    }
                },
            );
            let list_literal = chumsky::prelude::group((
                symbol(TokenValue::BraceOpen),
                expr.clone()
                    .separated_by(symbol(TokenValue::Comma))
                    .allow_trailing()
                    .collect::<Vec<_>>(),
                symbol(TokenValue::BraceClose),
            ))
            .map(
                |(open, asts, close): (Token, Vec<ExprAst>, Token)| ExprAst {
                    span: open.span.merged_with(close.span),
                    node: ExprAstNode::ListLiteral(asts),
                },
            );
            let memory_read = chumsky::prelude::group((
                symbol(TokenValue::BracketOpen),
                expr.clone(),
                symbol(TokenValue::BracketClose),
            ))
            .map(
                |(open, ast, close): (Token, ExprAst, Token)| ExprAst {
                    span: open.span.merged_with(close.span),
                    node: ExprAstNode::MemoryRead(Box::new(ast)),
                },
            );
            let here_label = HereLabelKind::parser().map(|(span, kind)| {
                ExprAst { span, node: ExprAstNode::HereLabel(kind) }
            });
            let identifier = CompoundIdAst::parser().map(|compound| ExprAst {
                span: compound.span,
                node: ExprAstNode::Identifier(compound),
            });

            let expr_atom = chumsky::prelude::choice((
                parenthesized_expr.clone(),
                here_label.contextual().configure(|_, lang| {
                    matches!(lang, Language::Assembly | Language::Macro)
                }),
                identifier,
                memory_read
                    .contextual()
                    .configure(|_, lang| matches!(lang, Language::Debugger)),
                list_literal,
                bool_literal(),
                int_literal(),
                str_literal(),
                wildcard(),
            ))
            .labelled("subexpression");

            enum ExprAtomSuffix {
                Call(ExprAst),
                Index(SrcSpan, ExprAst),
                Length(Token),
            }
            let call_suffix = parenthesized_expr.map(ExprAtomSuffix::Call);
            let index_suffix = chumsky::prelude::group((
                symbol(TokenValue::BracketOpen),
                expr,
                symbol(TokenValue::BracketClose),
            ))
            .map(|(open, index, close)| {
                ExprAtomSuffix::Index(open.span.merged_with(close.span), index)
            });
            let length_suffix =
                symbol(TokenValue::Pound).map(ExprAtomSuffix::Length);
            let any_suffix = chumsky::prelude::choice((
                call_suffix,
                index_suffix,
                length_suffix,
            ));
            let suffixed_expr =
                expr_atom.foldl(any_suffix.repeated(), |base, suffix| {
                    match suffix {
                        ExprAtomSuffix::Call(arg) => ExprAst {
                            span: base.span.merged_with(arg.span),
                            node: ExprAstNode::Apply(
                                Box::new(base),
                                Box::new(arg),
                            ),
                        },
                        ExprAtomSuffix::Index(bracket_span, index) => {
                            ExprAst {
                                span: base.span.merged_with(bracket_span),
                                node: ExprAstNode::Index(
                                    bracket_span,
                                    Box::new(base),
                                    Box::new(index),
                                ),
                            }
                        }
                        ExprAtomSuffix::Length(op) => {
                            ExprAst::unop(UnOpAst::Length, op, base)
                        }
                    }
                });

            let pratt_expr = suffixed_expr.pratt((
                pratt::infix(
                    pratt::right(BIND_EXPONENTIATE),
                    symbol(TokenValue::StarStar),
                    |l, o, r, _| ExprAst::binop(BinOpAst::Pow, l, o, r),
                ),
                (
                    pratt::prefix(
                        BIND_UNARY_PREFIX,
                        symbol(TokenValue::And),
                        |op, arg, _| ExprAst::unop(UnOpAst::AddrOf, op, arg),
                    ),
                    pratt::prefix(
                        BIND_UNARY_PREFIX,
                        symbol(TokenValue::Tilde),
                        |op, arg, _| ExprAst::unop(UnOpAst::BitNot, op, arg),
                    ),
                    pratt::prefix(
                        BIND_UNARY_PREFIX,
                        symbol(TokenValue::Bang),
                        |op, arg, _| ExprAst::unop(UnOpAst::LogicNot, op, arg),
                    ),
                    pratt::prefix(
                        BIND_UNARY_PREFIX,
                        symbol(TokenValue::Minus),
                        |op, arg, _| ExprAst::unop(UnOpAst::Negate, op, arg),
                    ),
                    pratt::prefix(
                        BIND_UNARY_PREFIX,
                        symbol(TokenValue::Plus),
                        |op, arg, _| ExprAst::unop(UnOpAst::Plus, op, arg),
                    ),
                    pratt::prefix(
                        BIND_UNARY_PREFIX,
                        symbol(TokenValue::Star),
                        |op, arg, _| ExprAst::unop(UnOpAst::WithAddr, op, arg),
                    ),
                ),
                (
                    pratt::infix(
                        pratt::left(BIND_MULTIPLICATIVE),
                        symbol(TokenValue::Star),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Mul, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_MULTIPLICATIVE),
                        symbol(TokenValue::Slash),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Div, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_MULTIPLICATIVE),
                        symbol(TokenValue::Percent),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Mod, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_MULTIPLICATIVE),
                        symbol(TokenValue::PercentPercent),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Interp, l, o, r),
                    ),
                ),
                (
                    pratt::infix(
                        pratt::left(BIND_ADDITIVE),
                        symbol(TokenValue::PlusPlus),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Concat, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_ADDITIVE),
                        symbol(TokenValue::Plus),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Add, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_ADDITIVE),
                        symbol(TokenValue::Minus),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Sub, l, o, r),
                    ),
                ),
                (
                    pratt::infix(
                        pratt::left(BIND_BIT_SHIFT),
                        symbol(TokenValue::LessLess),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Shl, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_BIT_SHIFT),
                        symbol(TokenValue::GreaterGreater),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Shr, l, o, r),
                    ),
                ),
                (
                    pratt::infix(
                        pratt::left(BIND_BITWISE_AND),
                        symbol(TokenValue::Bang),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Byte, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_BITWISE_AND),
                        symbol(TokenValue::BangBang),
                        |l, o, r, _| ExprAst::binop(BinOpAst::Word, l, o, r),
                    ),
                    pratt::infix(
                        pratt::left(BIND_BITWISE_AND),
                        symbol(TokenValue::And),
                        |l, o, r, _| ExprAst::binop(BinOpAst::BitAnd, l, o, r),
                    ),
                ),
                pratt::infix(
                    pratt::left(BIND_BITWISE_XOR),
                    symbol(TokenValue::Caret),
                    |l, o, r, _| ExprAst::binop(BinOpAst::BitXor, l, o, r),
                ),
                pratt::infix(
                    pratt::left(BIND_BITWISE_OR),
                    symbol(TokenValue::Or),
                    |l, o, r, _| ExprAst::binop(BinOpAst::BitOr, l, o, r),
                ),
                (
                    pratt::infix(
                        pratt::none(BIND_COMPARISON),
                        symbol(TokenValue::EqualsEquals),
                        |l, o, r, _| ExprAst::binop(BinOpAst::CmpEq, l, o, r),
                    ),
                    pratt::infix(
                        pratt::none(BIND_COMPARISON),
                        symbol(TokenValue::LessThan),
                        |l, o, r, _| ExprAst::binop(BinOpAst::CmpLt, l, o, r),
                    ),
                    pratt::infix(
                        pratt::none(BIND_COMPARISON),
                        symbol(TokenValue::LessEquals),
                        |l, o, r, _| ExprAst::binop(BinOpAst::CmpLe, l, o, r),
                    ),
                    pratt::infix(
                        pratt::none(BIND_COMPARISON),
                        symbol(TokenValue::GreaterThan),
                        |l, o, r, _| ExprAst::binop(BinOpAst::CmpGt, l, o, r),
                    ),
                    pratt::infix(
                        pratt::none(BIND_COMPARISON),
                        symbol(TokenValue::GreaterEquals),
                        |l, o, r, _| ExprAst::binop(BinOpAst::CmpGe, l, o, r),
                    ),
                    pratt::infix(
                        pratt::none(BIND_COMPARISON),
                        symbol(TokenValue::BangEquals),
                        |l, o, r, _| ExprAst::binop(BinOpAst::CmpNe, l, o, r),
                    ),
                ),
                pratt::infix(
                    pratt::right(BIND_LOGICAL_AND),
                    symbol(TokenValue::AndAnd),
                    |l, o, r, _| ExprAst::binop(BinOpAst::LogicAnd, l, o, r),
                ),
                pratt::infix(
                    pratt::left(BIND_LOGICAL_XOR),
                    symbol(TokenValue::CaretCaret),
                    |l, o, r, _| ExprAst::binop(BinOpAst::LogicXor, l, o, r),
                ),
                pratt::infix(
                    pratt::right(BIND_LOGICAL_OR),
                    symbol(TokenValue::OrOr),
                    |l, o, r, _| ExprAst::binop(BinOpAst::LogicOr, l, o, r),
                ),
            ));

            let conditional_expr = pratt_expr
                .clone()
                .then_ignore(symbol(TokenValue::Question))
                .then(pratt_expr.clone())
                .then_ignore(symbol(TokenValue::Colon))
                .repeated()
                .foldr(pratt_expr, |(pred, lhs), rhs| ExprAst {
                    span: pred.span.merged_with(rhs.span),
                    node: ExprAstNode::Conditional(
                        Box::new(pred),
                        Box::new(lhs),
                        Box::new(rhs),
                    ),
                });
            conditional_expr.labelled("expression")
        })
    }

    fn binop(
        binop: BinOpAst,
        lhs: ExprAst,
        op: Token,
        rhs: ExprAst,
    ) -> ExprAst {
        ExprAst {
            span: lhs.span.merged_with(rhs.span),
            node: ExprAstNode::BinOp(
                (op.span, binop),
                Box::new(lhs),
                Box::new(rhs),
            ),
        }
    }

    fn unop(unop: UnOpAst, op: Token, arg: ExprAst) -> ExprAst {
        ExprAst {
            span: op.span.merged_with(arg.span),
            node: ExprAstNode::UnOp((op.span, unop), Box::new(arg)),
        }
    }
}

//===========================================================================//

/// One node in the abstract syntax tree for an expression.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ExprAstNode {
    /// A function application.
    Apply(Box<ExprAst>, Box<ExprAst>),
    /// A binary operation between two subexpressions.
    BinOp((SrcSpan, BinOpAst), Box<ExprAst>, Box<ExprAst>),
    /// An boolean literal.
    BoolLiteral(bool),
    /// A ternary conditional.
    Conditional(Box<ExprAst>, Box<ExprAst>, Box<ExprAst>),
    /// A "here" label.  These will only parse when the `Language` is
    /// `Assembly` or `Macro`.
    HereLabel(HereLabelKind),
    /// An identifier.
    Identifier(CompoundIdAst),
    /// An indexing operation (e.g. into a list).
    Index(SrcSpan, Box<ExprAst>, Box<ExprAst>),
    /// An integer literal.
    IntLiteral(BigInt),
    /// A list literal.
    ListLiteral(Vec<ExprAst>),
    /// Reading from a memory location.
    MemoryRead(Box<ExprAst>),
    /// A string literal.
    StrLiteral(Rc<str>),
    /// A tuple literal.
    TupleLiteral(Vec<ExprAst>),
    /// A unary operation on a subexpression.
    UnOp((SrcSpan, UnOpAst), Box<ExprAst>),
    /// A wildcard (`_`) used as a subexpression.  This is always invalid
    /// (wildcards can only be used on the left-hand side of assignments), but
    /// this node kind is included to help provide a better error message.
    Wildcard,
}

//===========================================================================//

fn bool_literal<'a>() -> impl AtmaParser<'a, ExprAst> {
    chumsky::prelude::any()
        .try_map(|token: Token, span| {
            if let TokenValue::BoolLiteral(boolean) = token.value {
                Ok(ExprAst {
                    span: token.span,
                    node: ExprAstNode::BoolLiteral(boolean),
                })
            } else {
                Err(chumsky::error::Rich::custom(span, ""))
            }
        })
        .labelled("boolean literal")
}

fn int_literal<'a>() -> impl AtmaParser<'a, ExprAst> {
    chumsky::prelude::any()
        .try_map(|token: Token, span| {
            if let TokenValue::IntLiteral(int) = token.value {
                Ok(ExprAst {
                    span: token.span,
                    node: ExprAstNode::IntLiteral(int),
                })
            } else {
                Err(chumsky::error::Rich::custom(span, ""))
            }
        })
        .labelled("integer literal")
}

fn str_literal<'a>() -> impl AtmaParser<'a, ExprAst> {
    chumsky::prelude::any()
        .try_map(|token: Token, span| {
            if let TokenValue::StrLiteral(string) = token.value {
                Ok(ExprAst {
                    span: token.span,
                    node: ExprAstNode::StrLiteral(string),
                })
            } else {
                Err(chumsky::error::Rich::custom(span, ""))
            }
        })
        .labelled("string literal")
}

fn wildcard<'a>() -> impl AtmaParser<'a, ExprAst> {
    symbol(TokenValue::Underscore)
        .map(|token| ExprAst { span: token.span, node: ExprAstNode::Wildcard })
}

//===========================================================================//

#[cfg(test)]
mod tests {
    use super::super::atom::{Language, tokenize};
    use super::super::error::ParseResult;
    use super::super::id::{CompoundIdAst, IdentifierAst, IdentifierKind};
    use super::{BinOpAst, ExprAst, ExprAstNode};
    use crate::error::SrcSpan;
    use num_bigint::BigInt;
    use std::ops::Range;
    use std::rc::Rc;

    fn parse(input: &str) -> ParseResult<ExprAst> {
        ExprAst::parse(&tokenize(input)?, Language::Common)
    }

    fn int_node(value: i32) -> ExprAstNode {
        ExprAstNode::IntLiteral(BigInt::from(value))
    }

    fn int_ast(range: Range<usize>, value: i32) -> ExprAst {
        ExprAst {
            span: SrcSpan::from_byte_range(range),
            node: int_node(value),
        }
    }

    #[test]
    fn identifier() {
        assert_eq!(
            parse("foo::bar"),
            Ok(ExprAst {
                span: SrcSpan::from_byte_range(0..8),
                node: ExprAstNode::Identifier(CompoundIdAst {
                    span: SrcSpan::from_byte_range(0..8),
                    ids: vec![
                        IdentifierAst {
                            span: SrcSpan::from_byte_range(0..3),
                            name: Rc::from("foo"),
                            kind: IdentifierKind::Standard,
                        },
                        IdentifierAst {
                            span: SrcSpan::from_byte_range(5..8),
                            name: Rc::from("bar"),
                            kind: IdentifierKind::Standard,
                        },
                    ],
                    name: Rc::from("foo::bar"),
                }),
            })
        );
    }

    #[test]
    fn int_literal() {
        assert_eq!(parse("123"), Ok(int_ast(0..3, 123)));
    }

    #[test]
    fn addition() {
        assert_eq!(
            parse("1 + 2 + (3 + 4)"),
            Ok(ExprAst {
                span: SrcSpan::from_byte_range(0..15),
                node: ExprAstNode::BinOp(
                    (SrcSpan::from_byte_range(6..7), BinOpAst::Add),
                    Box::new(ExprAst {
                        span: SrcSpan::from_byte_range(0..5),
                        node: ExprAstNode::BinOp(
                            (SrcSpan::from_byte_range(2..3), BinOpAst::Add),
                            Box::new(int_ast(0..1, 1)),
                            Box::new(int_ast(4..5, 2)),
                        ),
                    }),
                    Box::new(ExprAst {
                        span: SrcSpan::from_byte_range(8..15),
                        node: ExprAstNode::BinOp(
                            (SrcSpan::from_byte_range(11..12), BinOpAst::Add),
                            Box::new(int_ast(9..10, 3)),
                            Box::new(int_ast(13..14, 4)),
                        ),
                    }),
                ),
            })
        );
    }
}

//===========================================================================//
