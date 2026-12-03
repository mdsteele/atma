use super::value::ExprType;
use crate::error::{Errs, SourceError, SrcLoc, SrcSpan};
use crate::parse::{
    CompoundIdAst, IdentifierAst, IdentifierKind, LValueAst, LValueAstNode,
};
use std::rc::Rc;

//===========================================================================//

/// A specialized `Result` type for declaring variables.
pub type DeclareResult<T> = Result<T, Errs<DeclareError>>;

//===========================================================================//

/// An error encountered while declaring variables.
#[derive(Debug)]
pub enum DeclareError {
    /// Tried to declare a new variable using a builtin name.
    CannotDeclareBuiltin {
        /// The builtin name.
        name: Rc<str>,
        /// The source code location where the builtin name was used as an
        /// L-value.
        lvalue_span: SrcSpan,
    },
    /// Tried to declare a new variable with a compound identifier.
    CannotDeclareCompoundId {
        /// The compound identifier name.
        name: Rc<str>,
        /// The source code location where the compound identifier was used as
        /// an L-value.
        lvalue_span: SrcSpan,
    },
    /// Tried to declare a new variable using a indexed L-value.
    CannotDeclareIndexedLocation {
        /// The source code span for the indexed L-value.
        lvalue_span: SrcSpan,
    },
    /// Tried to declare a new variable using a memory location L-value.
    CannotDeclareMemoryLocation {
        /// The source code span for the memory location L-value.
        lvalue_span: SrcSpan,
    },
    /// Tried to declare variables using a tuple L-value that doesn't match the
    /// expression type.
    TupleDeclarationMismatch {
        /// The source code span for the mismatchd tuple L-value (which may be
        /// only a part of the full L-value, e.g. if nested within another
        /// tuple L-value).
        lvalue_span: SrcSpan,
        /// The number of items in the tuple L-value.
        num_lvalue_items: usize,
        /// The number of tuple itmes in the corresponding part of the
        /// expression type (or 1, if the corresponding part of the expression
        /// type isn't a tuple at all).
        num_subexpr_items: usize,
        /// The source code span for the full expression (not just the part
        /// corresponding to this tuple L-value).
        full_expr_span: SrcSpan,
        /// The expression type for the full expression (not just the part
        /// corresponding to this tuple L-value).
        full_expr_type: ExprType,
    },
}

impl DeclareError {
    /// Converts the error into a `SourceError`, using the given path for the
    /// source file containing the expression.
    pub fn to_source_error(self, path: &Rc<str>) -> SourceError {
        match self {
            Self::CannotDeclareBuiltin { name, lvalue_span } => {
                let message =
                    format!("cannot use `{name}` as a variable name");
                let note = "`%foo` names are reserved for builtins";
                SourceError::new(SrcLoc::new(path, lvalue_span), message)
                    .with_primary_label("")
                    .with_note(note)
            }
            Self::CannotDeclareCompoundId { name, lvalue_span } => {
                let message =
                    format!("cannot declare compound identifier `{name}`");
                let note = "Consider removing the double-colons";
                SourceError::new(SrcLoc::new(path, lvalue_span), message)
                    .with_primary_label("")
                    .with_note(note)
            }
            Self::CannotDeclareIndexedLocation { lvalue_span } => {
                let message =
                    "cannot declare a new variable at an indexed location";
                SourceError::new(SrcLoc::new(path, lvalue_span), message)
                    .with_primary_label("")
            }
            Self::CannotDeclareMemoryLocation { lvalue_span } => {
                let message =
                    "cannot declare a new variable at a memory location";
                SourceError::new(SrcLoc::new(path, lvalue_span), message)
                    .with_primary_label("")
            }
            Self::TupleDeclarationMismatch {
                lvalue_span,
                num_lvalue_items,
                num_subexpr_items,
                full_expr_span,
                full_expr_type,
            } => {
                let message = "mismatched declaration type";
                let label1 = format!(
                    "found {num_lvalue_items} items here, but expected \
                     {num_subexpr_items}"
                );
                let label2 = format!("this has type {full_expr_type}");
                SourceError::new(SrcLoc::new(path, lvalue_span), message)
                    .with_primary_label(label1)
                    .with_label(SrcLoc::new(path, full_expr_span), label2)
            }
        }
    }
}

//===========================================================================//

/// A type environment in which variables can be declared.
pub(crate) trait DeclareEnv {
    type DeclKind;

    fn consume_lvalue_error(&mut self);

    fn consume_lvalue_variable(
        &mut self,
        id: IdentifierAst,
        expr_type: ExprType,
        kind: Self::DeclKind,
    );

    fn consume_lvalue_wildcard(&mut self);

    fn expand_lvalue_tuple(
        &mut self,
        lvalue_span: SrcSpan,
        num_lvalue_items: usize,
        tuple_kind: Self::DeclKind,
    ) -> Vec<Self::DeclKind>;

    fn declare_lvalue(
        &mut self,
        lvalue_ast: LValueAst,
        full_expr_span: SrcSpan,
        full_expr_type: &ExprType,
        subexpr_type: &ExprType,
        subexpr_kind: Self::DeclKind,
    ) -> DeclareResult<()> {
        declare_lvalue_node(
            self,
            lvalue_ast,
            full_expr_span,
            full_expr_type,
            subexpr_type,
            subexpr_kind,
        )
    }
}

//===========================================================================//

fn declare_lvalue_node<E: DeclareEnv + ?Sized>(
    env: &mut E,
    lvalue_ast: LValueAst,
    full_expr_span: SrcSpan,
    full_expr_type: &ExprType,
    subexpr_type: &ExprType,
    subexpr_kind: E::DeclKind,
) -> DeclareResult<()> {
    match lvalue_ast.node {
        LValueAstNode::Index(_base_ast, _bracket_span, _index_ast) => {
            env.consume_lvalue_error();
            Err(Errs::one(DeclareError::CannotDeclareIndexedLocation {
                lvalue_span: lvalue_ast.span,
            }))
        }
        LValueAstNode::Memory(_expr_ast) => {
            env.consume_lvalue_error();
            Err(Errs::one(DeclareError::CannotDeclareMemoryLocation {
                lvalue_span: lvalue_ast.span,
            }))
        }
        LValueAstNode::Tuple(item_asts) => declare_tuple_lvalue(
            env,
            lvalue_ast.span,
            item_asts,
            full_expr_span,
            full_expr_type,
            subexpr_type,
            subexpr_kind,
        ),
        LValueAstNode::Variable(compound) => {
            declare_variable_lvalue(env, compound, subexpr_type, subexpr_kind)
        }
        LValueAstNode::Wildcard => {
            env.consume_lvalue_wildcard();
            Ok(())
        }
    }
}

fn declare_tuple_lvalue<E: DeclareEnv + ?Sized>(
    env: &mut E,
    lvalue_span: SrcSpan,
    item_asts: Vec<LValueAst>,
    full_expr_span: SrcSpan,
    full_expr_type: &ExprType,
    subexpr_type: &ExprType,
    subexpr_kind: E::DeclKind,
) -> DeclareResult<()> {
    let mut errs = Errs::<DeclareError>::new();
    let num_lvalue_items = item_asts.len();
    let item_types: Result<Rc<[ExprType]>, usize> = match subexpr_type {
        ExprType::Bottom | ExprType::Undefined => {
            Ok(Rc::from(vec![subexpr_type.clone(); num_lvalue_items]))
        }
        ExprType::Tuple(item_types) => {
            let num_subexpr_items = item_types.len();
            if num_subexpr_items == num_lvalue_items {
                Ok(item_types.clone())
            } else {
                Err(num_subexpr_items)
            }
        }
        _ => Err(1),
    };
    let item_types = item_types.unwrap_or_else(|num_subexpr_items| {
        errs.push(DeclareError::TupleDeclarationMismatch {
            lvalue_span,
            num_lvalue_items,
            num_subexpr_items,
            full_expr_span,
            full_expr_type: full_expr_type.clone(),
        });
        Rc::from(vec![ExprType::Undefined; num_lvalue_items])
    });
    let item_kinds =
        env.expand_lvalue_tuple(lvalue_span, num_lvalue_items, subexpr_kind);
    for ((item_type, item_ast), item_kind) in
        item_types.iter().zip(item_asts).zip(item_kinds)
    {
        errs.also(declare_lvalue_node(
            env,
            item_ast,
            full_expr_span,
            full_expr_type,
            item_type,
            item_kind,
        ));
    }
    errs.result()
}

fn declare_variable_lvalue<E: DeclareEnv + ?Sized>(
    env: &mut E,
    mut compound: CompoundIdAst,
    subexpr_type: &ExprType,
    subexpr_kind: E::DeclKind,
) -> DeclareResult<()> {
    if let Some(id) = compound.ids.pop()
        && compound.ids.is_empty()
    {
        match id.kind {
            IdentifierKind::Standard => {
                env.consume_lvalue_variable(
                    id,
                    subexpr_type.clone(),
                    subexpr_kind,
                );
                Ok(())
            }
            IdentifierKind::Builtin => {
                env.consume_lvalue_error();
                Err(Errs::one(DeclareError::CannotDeclareBuiltin {
                    name: id.name,
                    lvalue_span: compound.span,
                }))
            }
            IdentifierKind::Placeholder => unreachable!(),
        }
    } else {
        env.consume_lvalue_error();
        Err(Errs::one(DeclareError::CannotDeclareCompoundId {
            name: compound.name,
            lvalue_span: compound.span,
        }))
    }
}

//===========================================================================//
