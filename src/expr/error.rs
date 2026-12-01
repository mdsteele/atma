use super::func::ExprFuncEvalError;
use super::template::TemplateParseError;
use super::value::{ExprType, ExprValue};
use crate::error::{Errs, SourceContext, SourceError, SrcLoc, SrcSpan};
use crate::parse::{BinOpAst, UnOpAst};
use num_bigint::{BigInt, BigUint};
use std::num::NonZero;
use std::rc::Rc;

//===========================================================================//

pub(crate) type ExprStatic = Result<ExprValue, ExprNotStaticReason>;

/// A specialized `Result` type for expression typechecking.
pub type ExprTypeResult<T> = Result<T, Errs<ExprTypeError>>;

//===========================================================================//

/// An error encountered while typechecking an expression.
#[derive(Debug)]
pub enum ExprTypeError {
    /// Found a binary operator whose result type is ambiguous given its
    /// arguments' expression types.
    AmbiguousBinaryOpResultType {
        /// The source code span for the binary operator.
        op_span: SrcSpan,
        /// The binary operator.
        op: BinOpAst,
        /// The source code span for the left-hand side of the binary operator.
        lhs_span: SrcSpan,
        /// The expression type of the left-hand side of the binary operator.
        lhs_type: ExprType,
        /// The source code span for the right-hand side of the binary
        /// operator.
        rhs_span: SrcSpan,
        /// The expression type of the right-hand side of the binary operator.
        rhs_type: ExprType,
    },
    /// An anonymous label reference tried to refer to an anonymous label index
    /// that doesn't exist in the current scope.
    AnonymousLabelReferenceOutOfBounds {
        /// The source code location for the anonymous label reference.
        reference_span: SrcSpan,
        /// True if this was a forward reference (to an upcoming anonymous
        /// label), false if it was a backward reference (to a previous
        /// anonymous label).
        forward: bool,
        /// How many anonymous labels forward/backward the reference referred
        /// to.
        reference_count: NonZero<usize>,
        /// How many anonymous labels actually exist in the current scope
        /// forward/backward from the reference.
        actual_count: usize,
    },
    /// Found a binary operator that cannot be applied to its arguments'
    /// expression types.
    CannotApplyBinaryOpToTypes {
        /// The source code span for the binary operator.
        op_span: SrcSpan,
        /// The binary operator.
        op: BinOpAst,
        /// The source code span for the left-hand side of the binary operator.
        lhs_span: SrcSpan,
        /// The expression type of the left-hand side of the binary operator.
        lhs_type: ExprType,
        /// The source code span for the right-hand side of the binary
        /// operator.
        rhs_span: SrcSpan,
        /// The expression type of the right-hand side of the binary operator.
        rhs_type: ExprType,
    },
    /// Found a unary operator that cannot be applied to its argument's
    /// expression type.
    CannotApplyUnaryOpToType {
        /// The source code span for the unary operator.
        op_span: SrcSpan,
        /// The unary operator.
        op: UnOpAst,
        /// The source code span for the argument to the unary operator.
        arg_span: SrcSpan,
        /// The expression type of the argument to the unary operator.
        arg_type: ExprType,
    },
    /// Tried to call a function with an argument of the wrong type.
    CannotCallFuncWithType {
        /// The source code span for the function expression that we tried to
        /// call.
        func_span: SrcSpan,
        /// The expression type of the function expression that we tried to
        /// call.
        func_type: ExprType,
        /// The source code span for the argument to the function.
        arg_span: SrcSpan,
        /// The actual expression type of the argument to the function.
        arg_type: ExprType,
        /// The required expression type for the function parameter.
        param_type: ExprType,
    },
    /// Tried to call a non-function as though it were a function.
    CannotCallType {
        /// The source code span for the non-function expression that we tried
        /// to call.
        func_span: SrcSpan,
        /// The expression type of the non-function expression that we tried to
        /// call.
        func_type: ExprType,
    },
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
    /// Found an expression of invalid type being indexed into, as though it
    /// were a list or tuple.
    CannotIndexIntoType {
        /// The source code span for the indexing brackets.
        bracket_span: SrcSpan,
        /// The source code span for the expression being indexed.
        indexed_span: SrcSpan,
        /// The expression type of the expression being indexed.
        indexed_type: ExprType,
    },
    /// Found an interpolation operation whose argument type does not match its
    /// template.
    CannotInterpolateTypeIntoTemplate {
        /// The source code span for the interpolation operator.
        op_span: SrcSpan,
        /// The source code span for the template expression.
        template_span: SrcSpan,
        /// The source code span for the argument expression.
        arg_span: SrcSpan,
        /// The expression type of the argument expression.
        arg_type: ExprType,
        /// The required expression type for the template parameter.
        param_type: ExprType,
    },
    /// Found an error message expression (e.g. for an assertion) with an
    /// invalid type.
    CannotUseTypeAsErrorMessage {
        /// The source code span for the message expression.
        expr_span: SrcSpan,
        /// The expression type of the message expression.
        expr_type: ExprType,
    },
    /// Found a list or tuple indexing operation with an index expression of
    /// invalid type.
    CannotUseTypeAsIndex {
        /// The source code span for the index expression.
        index_span: SrcSpan,
        /// The expression type of the index expression.
        index_type: ExprType,
    },
    /// A for loop iterator was specified using an expression of invalid type.
    CannotUseTypeAsIterator {
        /// The source code span for the iterator expression.
        expr_span: SrcSpan,
        /// The type of the expression.
        expr_type: ExprType,
    },
    /// A memory address was specified using an expression of the wrong type.
    CannotUseTypeAsMemoryAddress {
        /// The source code location for the memory address expression.
        expr_span: SrcSpan,
        /// The type of the expression.
        expr_type: ExprType,
    },
    /// A control flow predicate was specified using a non-boolean expression.
    CannotUseTypeAsPredicate {
        /// The source code span for the predicate expression.
        expr_span: SrcSpan,
        /// The type of the expression.
        expr_type: ExprType,
    },
    /// Found an interpolation operation whose template isn't a string.
    CannotUseTypeAsTemplate {
        /// The source code span for the non-string expression that we tried
        /// to use as a template.
        template_span: SrcSpan,
        /// The expression type of the non-string expression that we tried to
        /// use as a template.
        template_type: ExprType,
    },
    /// Found a ternary condition expression whose branches don't have the same
    /// expression type.
    ConditionBranchesMustBeSameType {
        /// The source code span for the `true` branch of the conditional.
        true_branch_span: SrcSpan,
        /// The expression type of the `true` branch of the conditional.
        true_branch_type: ExprType,
        /// The source code span for the `false` branch of the conditional.
        false_branch_span: SrcSpan,
        /// The expression type of the `false` branch of the conditional.
        false_branch_type: ExprType,
    },
    /// Failed to parse an interpolation template string.
    InterpolationTemplateParseError {
        /// The source code span for the template expression.
        template_span: SrcSpan,
        /// The static template string value that failed to parse.
        template_string: Rc<str>,
        /// The parse error.
        error: TemplateParseError,
    },
    /// Found a interpolation operation with a non-static template string.
    InterpolationTemplateNotStatic {
        /// The source code span for the template expression.
        template_span: SrcSpan,
        /// The reason that the template string isn't static.
        reason: ExprNotStaticReason,
    },
    /// Found a list literal expression whose items don't all have the same
    /// expression type.
    ListItemsMustAllBeSameType {
        /// The source code span for the first item in the list.
        first_item_span: SrcSpan,
        /// The expression type of the first item in the list.
        first_item_type: ExprType,
        /// The source code span for another item in the list.
        other_item_span: SrcSpan,
        /// The expression type of the other item in the list.
        other_item_type: ExprType,
    },
    /// Found a "here" label (e.g. `$<`) outside of any `.SECTION` directive.
    HereLabelOutsideOfAnySection {
        /// The source code span for the "here" label.
        span: SrcSpan,
    },
    /// Tried to use an identifier whose name is reserved under the current
    /// architecture.
    ReservedIdentifier {
        /// The source code span for the  identifier.
        span: SrcSpan,
        /// The name of the identifier.
        name: Rc<str>,
        /// The name of the architecture under which the name is reserved.
        arch: Rc<str>,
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
    /// Found a tuple indexing operation with a non-static index expression.
    TupleIndexNotStatic {
        /// The source code span for the index expression.
        index_span: SrcSpan,
        /// The reason that the tuple index isn't static.
        reason: ExprNotStaticReason,
    },
    /// Found a tuple indexing operation with an index value that is out of
    /// range.
    TupleIndexOutOfRange {
        /// The source code span for the tuple expression.
        tuple_span: SrcSpan,
        /// The types of the tuple's items.
        item_types: Rc<[ExprType]>,
        /// The source code span for the index expression.
        index_span: SrcSpan,
        /// The (statically-known) value of the index.
        index_value: BigInt,
    },
    /// Found an identifier that was never declared.
    UnknownIdentifier {
        /// The source code span for the identifier.
        span: SrcSpan,
        /// The name of the identifier.
        name: Rc<str>,
    },
    /// Tried to read the value of a wildcard expression (`_`), rather than
    /// just assigning to it.
    WildcardAsValue {
        /// The source code span where the wildcard appears.
        span: SrcSpan,
    },
    /// Found a with-addr operator (unary `*`) outside of any context with a
    /// meaningful address space.
    WithAddrOutsideOfAnyAddrSpace {
        /// The source code span for the with-addr operator.
        op_span: SrcSpan,
    },
}

impl ExprTypeError {
    /// Converts the error into a `SourceError`, using the given path for the
    /// source file containing the expression.
    pub fn to_source_error(self, path: &Rc<str>) -> SourceError {
        match self {
            Self::AmbiguousBinaryOpResultType {
                op_span,
                op,
                lhs_span,
                lhs_type,
                rhs_span,
                rhs_type,
            } => {
                let (verb, _, _) = op.verb_conj_rev();
                let message = format!("ambiguous result type for {verb}");
                let lhs_label = format!("this has type {lhs_type}");
                let rhs_label = format!("this has type {rhs_type}");
                // TODO: Add a note indicating the possible result types.
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_label(SrcLoc::new(path, lhs_span), lhs_label)
                    .with_label(SrcLoc::new(path, rhs_span), rhs_label)
            }
            Self::AnonymousLabelReferenceOutOfBounds {
                reference_span,
                forward,
                reference_count: _,
                actual_count,
            } => {
                let message = "anonymous label reference out of bounds";
                let label = format!(
                    "{} anonymous label{} exist{} {} this",
                    if actual_count == 0 {
                        "no".to_string()
                    } else {
                        format!("only {}", actual_count)
                    },
                    if actual_count == 1 { "" } else { "s" },
                    if actual_count == 1 { "s" } else { "" },
                    if forward { "after" } else { "before" }
                );
                SourceError::new(SrcLoc::new(path, reference_span), message)
                    .with_primary_label(label)
            }
            Self::CannotApplyBinaryOpToTypes {
                op_span,
                op,
                lhs_span,
                lhs_type,
                rhs_span,
                rhs_type,
            } => {
                let (verb, conj, rev) = op.verb_conj_rev();
                let message = if rev {
                    format!("cannot {verb} {rhs_type} {conj} {lhs_type}")
                } else {
                    format!("cannot {verb} {lhs_type} {conj} {rhs_type}")
                };
                let lhs_label = format!("this has type {lhs_type}");
                let rhs_label = format!("this has type {rhs_type}");
                let mut error =
                    SourceError::new(SrcLoc::new(path, op_span), message)
                        .with_label(SrcLoc::new(path, lhs_span), lhs_label)
                        .with_label(SrcLoc::new(path, rhs_span), rhs_label);
                match (op, lhs_type, rhs_type) {
                    (BinOpAst::Add, ExprType::List(_), ExprType::List(_))
                    | (BinOpAst::Add, ExprType::String, ExprType::String) => {
                        error = error.with_note(
                            "To concatenate, use the `++` operator instead",
                        );
                    }
                    (
                        BinOpAst::BitXor,
                        ExprType::Boolean,
                        ExprType::Boolean,
                    ) => {
                        error = error.with_note(
                            "To logical-XOR, use the `^^` operator instead",
                        );
                    }
                    _ => {}
                }
                error
            }
            Self::CannotApplyUnaryOpToType {
                op_span,
                op,
                arg_span,
                arg_type,
            } => {
                let verb = op.verb();
                let message = format!("cannot {verb} {arg_type}");
                let label = format!("this has type {arg_type}");
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_label(SrcLoc::new(path, arg_span), label)
            }
            Self::CannotCallFuncWithType {
                func_span,
                func_type,
                arg_span,
                arg_type,
                param_type,
            } => {
                let message = format!(
                    "expected {param_type} argument, but found {arg_type}"
                );
                let func_label = format!("this has type {func_type}");
                let arg_label = format!("this has type {arg_type}");
                SourceError::new(SrcLoc::new(path, arg_span), message)
                    .with_label(SrcLoc::new(path, func_span), func_label)
                    .with_primary_label(arg_label)
            }
            Self::CannotCallType { func_span, func_type } => {
                let message =
                    format!("cannot call non-function type {func_type}");
                let label = format!("this has type {func_type}");
                SourceError::new(SrcLoc::new(path, func_span), message)
                    .with_primary_label(label)
            }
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
            Self::CannotIndexIntoType {
                bracket_span,
                indexed_span,
                indexed_type,
            } => {
                let message =
                    format!("cannot index into value of type {indexed_type}");
                let label = format!("this has type {indexed_type}");
                SourceError::new(SrcLoc::new(path, bracket_span), message)
                    .with_label(SrcLoc::new(path, indexed_span), label)
            }
            Self::CannotInterpolateTypeIntoTemplate {
                op_span,
                template_span,
                arg_span,
                arg_type,
                param_type,
            } => {
                let message = "invalid argument type for template string";
                let label1 =
                    format!("this template requires type {param_type}");
                let label2 = format!("this has type {arg_type}");
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_label(SrcLoc::new(path, template_span), label1)
                    .with_label(SrcLoc::new(path, arg_span), label2)
            }
            Self::CannotUseTypeAsErrorMessage { expr_span, expr_type } => {
                let message = format!(
                    "error message must be of type {}, not {expr_type}",
                    ExprType::String
                );
                let label = format!("this has type {expr_type}");
                SourceError::new(SrcLoc::new(path, expr_span), message)
                    .with_primary_label(label)
            }
            Self::CannotUseTypeAsIndex { index_span, index_type } => {
                let message = format!("cannot use {index_type} as an index");
                let label = format!("this has type {index_type}");
                SourceError::new(SrcLoc::new(path, index_span), message)
                    .with_primary_label(label)
            }
            Self::CannotUseTypeAsIterator { expr_span, expr_type } => {
                let message = format!("cannot iterate over {expr_type}");
                let label = format!("this has type {expr_type}");
                SourceError::new(SrcLoc::new(path, expr_span), message)
                    .with_primary_label(label)
            }
            Self::CannotUseTypeAsMemoryAddress { expr_span, expr_type } => {
                // TODO: Allow `ExprType::Label` as well.
                let message = format!(
                    "memory address must be of type {}, not {expr_type}",
                    ExprType::Integer
                );
                let label = format!("this has type {expr_type}");
                SourceError::new(SrcLoc::new(path, expr_span), message)
                    .with_primary_label(label)
            }
            Self::CannotUseTypeAsPredicate { expr_span, expr_type } => {
                let message = format!(
                    "predicate must be of type {}, not {expr_type}",
                    ExprType::Boolean
                );
                let label = format!("this has type {expr_type}");
                SourceError::new(SrcLoc::new(path, expr_span), message)
                    .with_primary_label(label)
            }
            Self::CannotUseTypeAsTemplate { template_span, template_type } => {
                let message = format!(
                    "cannot use {template_type} as an interpolation template"
                );
                let label = format!("this has type {template_type}");
                SourceError::new(SrcLoc::new(path, template_span), message)
                    .with_primary_label(label)
            }
            Self::ConditionBranchesMustBeSameType {
                true_branch_span,
                true_branch_type,
                false_branch_span,
                false_branch_type,
            } => {
                let branches_span =
                    true_branch_span.merged_with(false_branch_span);
                let message =
                    "both sides of a conditional must have the same type";
                let label1 = format!("this has type {true_branch_type}");
                let label2 = format!("this has type {false_branch_type}");
                SourceError::new(SrcLoc::new(path, branches_span), message)
                    .with_label(SrcLoc::new(path, true_branch_span), label1)
                    .with_label(SrcLoc::new(path, false_branch_span), label2)
            }
            Self::InterpolationTemplateParseError {
                template_span,
                template_string,
                error,
            } => {
                let message =
                    format!("could not parse template {template_string:?}");
                let label = error.into_label_string();
                SourceError::new(SrcLoc::new(path, template_span), message)
                    .with_primary_label(label)
            }
            Self::InterpolationTemplateNotStatic { template_span, reason } => {
                let message = "interpolation template must be static";
                let label = "this expression isn't static";
                SourceError::new(SrcLoc::new(path, template_span), message)
                    .with_primary_label(label)
                    .with_context(&reason.context(path))
            }
            Self::ListItemsMustAllBeSameType {
                first_item_span,
                first_item_type,
                other_item_span,
                other_item_type,
            } => {
                let message = "all items in a list must have the same type";
                let label1 = format!("this has type {first_item_type}");
                let label2 = format!("this has type {other_item_type}");
                SourceError::new(SrcLoc::new(path, other_item_span), message)
                    .with_label(SrcLoc::new(path, first_item_span), label1)
                    .with_primary_label(label2)
            }
            Self::HereLabelOutsideOfAnySection { span } => {
                let message = "\"here\" labels must be within a .SECTION";
                SourceError::new(SrcLoc::new(path, span), message)
                    .with_primary_label("")
            }
            Self::ReservedIdentifier { span, name, arch } => {
                let message = format!(
                    "`{name}` is a reserved word under architecture {arch:?}"
                );
                SourceError::new(SrcLoc::new(path, span), message)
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
            Self::TupleIndexNotStatic { index_span, reason } => {
                let message = "tuple index must be static";
                let label = "this expression isn't static";
                SourceError::new(SrcLoc::new(path, index_span), message)
                    .with_primary_label(label)
                    .with_context(&reason.context(path))
            }
            Self::TupleIndexOutOfRange {
                tuple_span,
                item_types,
                index_span,
                index_value,
            } => {
                let message = "tuple index out of bounds";
                let label1 =
                    format!("this has type {}", ExprType::Tuple(item_types));
                let label2 = format!("this evaluates to {index_value}");
                SourceError::new(SrcLoc::new(path, index_span), message)
                    .with_label(SrcLoc::new(path, tuple_span), label1)
                    .with_primary_label(label2)
            }
            Self::UnknownIdentifier { span, name } => {
                let message = format!("unknown identifier: `{name}`");
                let label = "this identifier was never declared";
                SourceError::new(SrcLoc::new(path, span), message)
                    .with_primary_label(label)
            }
            Self::WildcardAsValue { span } => {
                let message = "wildcards can only appear on the left-hand \
                               side of an assignment";
                SourceError::new(SrcLoc::new(path, span), message)
                    .with_primary_label("not allowed here")
            }
            Self::WithAddrOutsideOfAnyAddrSpace { op_span } => {
                let message = "cannot make label from address outside of any \
                               address space";
                let label = "there's no address space in this context";
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_primary_label(label)
            }
        }
    }
}

//===========================================================================//

/// An error encountered while evaluating an expression.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ExprEvalError {
    /// Tried to bit shift an integer left/right by the given number of bits,
    /// but the shift amount was negative.
    BitShiftByNegative {
        /// The source code span for the right-hand side of the bit shift
        /// operation.
        rhs_span: SrcSpan,
        /// The value of the right-hand side of the bit shift operation.
        rhs_value: BigInt,
    },
    /// Tried to bit shift an integer left/right by the given number of bits,
    /// but the shift amount was too large.
    BitShiftOutOfRange {
        /// The source code span for the right-hand side of the bit shift
        /// operation.
        rhs_span: SrcSpan,
        /// The value of the right-hand side of the bit shift operation.
        rhs_value: BigUint,
    },
    /// Tried to select a byte at the given negative index.
    ByteSelectByNegative {
        /// The source code span for the right-hand side of the byte-select
        /// operation.
        rhs_span: SrcSpan,
        /// The value of the right-hand side of the byte-select operation.
        rhs_value: BigInt,
    },
    /// Tried to divide an integer, but the divisor was zero.
    DivideByZero {
        /// The source code span for the right-hand side of the division
        /// operation.
        rhs_span: SrcSpan,
    },
    /// Encountered an error while calling a function.
    FuncEvalError {
        /// The source code span for the argument expression.
        arg_span: SrcSpan,
        /// The evaluation error.
        error: ExprFuncEvalError,
    },
    /// Found a value of the wrong type.
    ///
    /// This shouldn't normally happen unless an object file has been
    /// corrupted, since ATMA normally performs static typechecking before
    /// evaluation.
    InvalidType {
        /// The source code span for the value expression.
        span: SrcSpan,
    },
    /// Tried to get and/or operate on the address of a label, but the label
    /// has not yet been resolved and its address is not yet known.
    LabelAddressUnresolved {
        /// The source code span for the operator that required the label's
        /// address.
        op_span: SrcSpan,
        /// The source code span for the unresolved label expression.
        label_span: SrcSpan,
    },
    /// Tried to index into a list, but the index was out of bounds.
    ListIndexOutOfBounds {
        /// The source code span for the list expression.
        list_span: SrcSpan,
        /// The length of the list.
        list_length: usize,
        /// The source code span for the index expression.
        index_span: SrcSpan,
        /// The value of the index.
        index_value: BigInt,
    },
    /// Tried to modulo an integer, but the modulus was zero.
    ModuloByZero {
        /// The source code span for the right-hand side of the modulo
        /// operation.
        rhs_span: SrcSpan,
    },
    /// Tried to exponentiate an integer with the given exponent, but the
    /// exponent was negative.
    PowNegativeExponent {
        /// The source code span for the right-hand side of the bit shift
        /// operation.
        rhs_span: SrcSpan,
        /// The value of the right-hand side of the bit shift operation.
        rhs_value: BigInt,
    },
    /// Tried to subtract one label from another, but the labels were in the
    /// given two different address spaces.
    SubtractLabelsInDifferentAddrspaces {
        /// The source code span for the subtraction operator.
        op_span: SrcSpan,
        /// The source code span for the left-hand side of the subtraction
        /// operation.
        lhs_span: SrcSpan,
        /// The address space of the left-hand side of the subtraction
        /// operation.
        lhs_space: Rc<str>,
        /// The source code span for the right-hand side of the subtraction
        /// operation.
        rhs_span: SrcSpan,
        /// The address space of the right-hand side of the subtraction
        /// operation.
        rhs_space: Rc<str>,
    },
    /// Tried to subtract one label from another, but the labels have not yet
    /// been resolved and the delta is not yet known.
    SubtractLabelsUnresolved {
        /// The source code span for the subtraction operator.
        op_span: SrcSpan,
        /// The source code span for the left-hand side of the subtraction
        /// operation.
        lhs_span: SrcSpan,
        /// The source code span for the right-hand side of the subtraction
        /// operation.
        rhs_span: SrcSpan,
    },
    /// Tried to select a word at the given negative index.
    WordSelectByNegative {
        /// The source code span for the right-hand side of the word-select
        /// operation.
        rhs_span: SrcSpan,
        /// The value of the right-hand side of the word-select operation.
        rhs_value: BigInt,
    },
}

impl ExprEvalError {
    /// Returns false if this evaluation error is solely due to unresolved
    /// addresses and might therefore no longer be an issue at a later stage;
    /// returns true if this error will definitely occur even after addresses
    /// are resolved.
    fn is_inevitable(&self) -> bool {
        !matches!(
            self,
            Self::LabelAddressUnresolved { .. }
                | Self::SubtractLabelsUnresolved { .. }
        )
    }

    /// Converts the error into a `SourceError`, using the given path for the
    /// source file containing the expression.
    pub fn to_source_error(self, path: &Rc<str>) -> SourceError {
        match self {
            Self::BitShiftByNegative { rhs_span, rhs_value } => {
                let message = "shift distance cannot be negative";
                let label = format!("this evaluates to {rhs_value}");
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
            Self::BitShiftOutOfRange { rhs_span, rhs_value } => {
                let message = "shift distance cannot be this large";
                let label = format!("this evaluates to {rhs_value}");
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
            Self::ByteSelectByNegative { rhs_span, rhs_value } => {
                let message = "byte-select index cannot be negative";
                let label = format!("this evaluates to {rhs_value}");
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
            Self::DivideByZero { rhs_span } => {
                let message = "divisor cannot be zero";
                let label = "this evaluates to 0";
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
            Self::FuncEvalError { arg_span, error } => {
                error.to_source_error(SrcLoc::new(path, arg_span))
            }
            Self::LabelAddressUnresolved { op_span, label_span } => {
                let message = "couldn't get address of unresolved label";
                let label = "the address of this label is not yet known";
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_label(SrcLoc::new(path, label_span), label)
            }
            Self::ModuloByZero { rhs_span } => {
                let message = "modulus cannot be zero";
                let label = "this evaluates to 0";
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
            Self::InvalidType { span } => {
                SourceError::new(SrcLoc::new(path, span), "invalid type")
                    .with_primary_label("")
            }
            Self::ListIndexOutOfBounds {
                list_span,
                list_length,
                index_span,
                index_value,
            } => {
                let message = "list index is out of range";
                let list_label = format!("this list has length {list_length}");
                let index_label = format!("this evaluates to {index_value}");
                SourceError::new(SrcLoc::new(path, index_span), message)
                    .with_label(SrcLoc::new(path, list_span), list_label)
                    .with_primary_label(index_label)
            }
            Self::PowNegativeExponent { rhs_span, rhs_value } => {
                let message = "exponent must be non-negative";
                let label = format!("this evaluates to {rhs_value}");
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
            Self::SubtractLabelsInDifferentAddrspaces {
                op_span,
                lhs_span,
                lhs_space,
                rhs_span,
                rhs_space,
            } => {
                let message =
                    "cannot subtract labels in different address spaces";
                let lhs_label =
                    format!("this label is in address space {lhs_space}");
                let rhs_label =
                    format!("this label is in address space {rhs_space}");
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_label(SrcLoc::new(path, lhs_span), lhs_label)
                    .with_label(SrcLoc::new(path, rhs_span), rhs_label)
            }
            Self::SubtractLabelsUnresolved { op_span, lhs_span, rhs_span } => {
                let message =
                    "the delta between these labels is not yet known";
                SourceError::new(SrcLoc::new(path, op_span), message)
                    .with_label(SrcLoc::new(path, lhs_span), "")
                    .with_label(SrcLoc::new(path, rhs_span), "")
            }
            Self::WordSelectByNegative { rhs_span, rhs_value } => {
                let message = "word-select index cannot be negative";
                let label = format!("this evaluates to {rhs_value}");
                SourceError::new(SrcLoc::new(path, rhs_span), message)
                    .with_primary_label(label)
            }
        }
    }
}

//===========================================================================//

/// Describes a reason why a particular expression isn't considered static.
#[derive(Clone, Debug)]
pub enum ExprNotStaticReason {
    /// Cannot statically evaluate the expression because the expression did
    /// not typecheck successfully.
    TypeError,
    /// Used to make certain compiler-internal expressions non-static by fiat.
    /// For example, this is used for "phantom" expressions that will never be
    /// evaluated, and are only relevant for typechecking (e.g. the untaken
    /// branch of a conditional whose predicate boolean is statically known).
    Fiat,
    /// Cannot statically evaluate the expression because an evaluation error
    /// would occur.
    StaticEvalError {
        /// The evaluation error that would occur if the expression were to be
        /// evaluated.
        error: ExprEvalError,
    },
    /// Cannot statically evaluate the expression because it depends on the
    /// runtime contents of the simulated memory bus.
    MemoryRead {
        /// The source code span where the expression reads from the simulated
        /// memory bus at runtime.
        span: SrcSpan,
    },
    /// Cannot statically evaluate the expression because it depends on the
    /// runtime contents of the simulated processor register.
    Register {
        /// The source code span where the register appears in the expression.
        span: SrcSpan,
        /// The name of the register.
        name: &'static str,
    },
    /// Cannot statically evaluate the expression because it depends on the
    /// value of a non-static variable.
    Variable {
        /// The source code span where the variable appears in the expression.
        span: SrcSpan,
        /// The name of the variable.
        name: Rc<str>,
        /// Additional context explaining the reason why the variable doesn't
        /// have a static value.
        context: VarNotStaticContext,
    },
}

impl ExprNotStaticReason {
    /// Augments `self` with the given source file path to produce a
    /// [`SourceContext`] object that can be passed to
    /// [`SourceError::with_context`].
    pub fn context(self, path: &Rc<str>) -> ExprNotStaticContext {
        ExprNotStaticContext { path: path.clone(), reason: self }
    }

    pub(crate) fn inevitable_eval_error(&self) -> Option<ExprEvalError> {
        if let Self::StaticEvalError { error } = self
            && error.is_inevitable()
        {
            Some(error.clone())
        } else {
            None
        }
    }

    /// Choses the more important of the two `ExprNotStaticReason`s to be
    /// reported.  If the two reasons are equally important, returns `self`.
    pub(crate) fn or(self, other: Self) -> Self {
        match (&self, &other) {
            (ExprNotStaticReason::TypeError, _) => self,
            (_, ExprNotStaticReason::TypeError) => other,
            (ExprNotStaticReason::Fiat, _) => self,
            (_, ExprNotStaticReason::Fiat) => other,
            (ExprNotStaticReason::StaticEvalError { error }, _)
                if error.is_inevitable() =>
            {
                self
            }
            (_, ExprNotStaticReason::StaticEvalError { error })
                if error.is_inevitable() =>
            {
                other
            }
            (ExprNotStaticReason::MemoryRead { .. }, _)
            | (ExprNotStaticReason::Register { .. }, _) => self,
            (_, ExprNotStaticReason::MemoryRead { .. })
            | (_, ExprNotStaticReason::Register { .. }) => other,
            _ => self,
        }
    }
}

//===========================================================================//

/// A [`SourceContext`] to explain why a particular expression isn't considered
/// static.
#[derive(Clone, Debug)]
pub struct ExprNotStaticContext {
    /// The path for the source code file that contains the expression.
    pub path: Rc<str>,
    /// The reason that the expression isn't static.
    pub reason: ExprNotStaticReason,
}

impl SourceContext for ExprNotStaticContext {
    fn annotate(&self, error: SourceError) -> SourceError {
        match &self.reason {
            ExprNotStaticReason::TypeError => error,
            ExprNotStaticReason::Fiat => error,
            ExprNotStaticReason::StaticEvalError { error: eval_error } => {
                let eval_error =
                    eval_error.clone().to_source_error(&self.path);
                let error = error.with_label(
                    eval_error.loc,
                    format!("...because {}", eval_error.message),
                );
                let error = eval_error
                    .labels
                    .into_iter()
                    .filter(|label| !label.message.is_empty())
                    .fold(error, |e, label| {
                        e.with_label(label.loc, label.message)
                    });
                eval_error
                    .notes
                    .into_iter()
                    .fold(error, |e, note| e.with_note(note))
            }
            ExprNotStaticReason::MemoryRead { span } => {
                let label = "...because it reads memory at runtime";
                error.with_label(SrcLoc::new(&self.path, *span), label)
            }
            ExprNotStaticReason::Register { span, name } => {
                let label = format!(
                    "...because it reads the {name} register at runtime"
                );
                error.with_label(SrcLoc::new(&self.path, *span), label)
            }
            ExprNotStaticReason::Variable { span, name, context } => {
                let label = format!("...because `{name}` isn't static");
                error
                    .with_label(SrcLoc::new(&self.path, *span), label)
                    .with_context(context)
            }
        }
    }
}

//===========================================================================//

/// A [`SourceContext`] to explain why a particular variable doesn't have a
/// static value.
#[derive(Clone, Debug)]
pub enum VarNotStaticContext {
    /// The variable was defined to be equal to an expression that is itself
    /// not static.
    DefinitionNotStatic(Rc<ExprNotStaticContext>),
    /// The variable is a special builtin whose value won't be determined until
    /// link time.  The `SrcLoc` indicates the declaration from which this
    /// associated builtin was derived.
    DeterminedAtLinkTime(SrcLoc),
    /// The variable was declared to be mutable at run time, so it doesn't have
    /// a single known static value.  The `SrcLoc` indicates where the variable
    /// was declared.
    MutableAtRunTime(SrcLoc),
    /// The variable is a loop variable whose value changes at run time.  The
    /// `SrcLoc` indicates where the variable was declared.
    RuntimeLoopVariable(SrcLoc),
}

impl SourceContext for VarNotStaticContext {
    fn annotate(&self, error: SourceError) -> SourceError {
        match self {
            Self::DefinitionNotStatic(context) => {
                error.with_context(Rc::as_ref(context))
            }
            Self::DeterminedAtLinkTime(loc) => {
                let label = "...because its value is determined at link time";
                error.with_label(loc.clone(), label)
            }
            Self::MutableAtRunTime(loc) => {
                let label = "...because it's mutable at run time";
                error.with_label(loc.clone(), label)
            }
            Self::RuntimeLoopVariable(loc) => {
                let label = "...because it's a runtime loop variable";
                error.with_label(loc.clone(), label)
            }
        }
    }
}

//===========================================================================//
