use crate::error::{
    Errs, SourceContext, SourceError, SrcCacheError, SrcLoc, SrcSpan,
};
use crate::expr::{
    ExprEvalError, ExprNotStaticReason, ExprType, ExprTypeError,
};
use crate::parse::ParseError;
use std::io;
use std::rc::Rc;

//===========================================================================//

/// A span of byte offsets within a particular ADS source code context.
#[derive(Clone, Debug)]
pub struct AdsSrcLoc {
    /// The span of byte offsets within the context.
    pub span: SrcSpan,
    /// The file context that this location exists within.
    pub context: Rc<AdsSrcContext>,
}

impl AdsSrcLoc {
    /// Returns the primary [`SrcLoc`] for `self`, ignoring any further
    /// context.
    pub(super) fn primary(&self) -> SrcLoc {
        SrcLoc { path: self.context.path.clone(), span: self.span }
    }
}

//===========================================================================//

/// A context in which an [`AdsSrcLoc`] exists.
#[derive(Debug)]
pub struct AdsSrcContext {
    /// The path for the source code file.
    pub path: Rc<str>,
    /// The parent context that gave rise to this context.
    pub parent: AdsSrcParent,
}

impl AdsSrcContext {
    pub(crate) fn root(path: Rc<str>) -> AdsSrcContext {
        AdsSrcContext { path, parent: AdsSrcParent::Root }
    }
}

impl SourceContext for AdsSrcContext {
    fn annotate(&self, mut error: SourceError) -> SourceError {
        let mut context: &AdsSrcContext = self;
        loop {
            match &context.parent {
                AdsSrcParent::Root => return error,
                AdsSrcParent::Use(loc) => {
                    let label =
                        format!("Included `{}` from here", context.path);
                    error = error.with_label(
                        SrcLoc::new(&loc.context.path, loc.span),
                        label,
                    );
                    context = &loc.context;
                }
            }
        }
    }
}

//===========================================================================//

/// Describes the circumstances that gave rise to a particular
/// [`AdsSrcContext`].
#[derive(Debug)]
pub enum AdsSrcParent {
    /// Indicates that the context has no parent; it is already the main ADS
    /// script file.
    Root,
    /// Indicates that the context was created by a `use` statement, whose path
    /// expression is at the given location.
    Use(AdsSrcLoc),
}

//===========================================================================//

/// A specialized `Result` type for compiling ADS code.
pub type AdsResult<T> = Result<T, Errs<AdsError>>;

//===========================================================================//

/// An error encountered while compiling ADS code.
#[derive(Debug)]
pub enum AdsError {
    /// Tried to mutate a built-in value.
    CannotMutateBuiltin {
        /// The name of the builtin.
        name: Rc<str>,
        /// The source code location where the builtin was used as an lvalue.
        lvalue_loc: AdsSrcLoc,
    },
    /// Tried to mutate an immutable variable.
    CannotMutateImmutableVariable {
        /// The name of the variable.
        name: Rc<str>,
        /// The source code location where the variable was used as an lvalue.
        lvalue_loc: AdsSrcLoc,
        /// The source code location for the variable's declaration.
        decl_loc: AdsSrcLoc,
    },
    /// Tried to mutate a symbol from the symbol table.
    CannotMutateSymbol {
        /// The name of the symbol.
        name: Rc<str>,
        /// The source code location where the symbol was used as an lvalue.
        lvalue_loc: AdsSrcLoc,
    },
    /// An expression failed to typecheck.
    ExprTypeError {
        /// The context that the expression appeared within.
        context: Rc<AdsSrcContext>,
        /// The typechecking error.
        error: ExprTypeError,
    },
    /// An piece of ADS source code failed to parse.
    ParseError {
        /// The context that the parse error occurred within.
        context: Rc<AdsSrcContext>,
        /// The parse error.
        error: ParseError,
    },
    /// A source code path was specified using a non-static string expression.
    PathNotStatic {
        /// The source code location for the non-static expression.
        expr_loc: AdsSrcLoc,
        /// The reason that the expression isn't static.
        reason: ExprNotStaticReason,
    },
    /// A source code path was specified using a non-string expression.
    PathTypeError {
        /// The source code location for the non-string expression.
        expr_loc: AdsSrcLoc,
        /// The type of the expression.
        expr_type: ExprType,
    },
    /// A processor name was specified using a non-static string expression.
    ProcNotStatic {
        /// The source code location for the non-static expression.
        expr_loc: AdsSrcLoc,
        /// The reason that the expression isn't static.
        reason: ExprNotStaticReason,
    },
    /// A processor name was specified using a non-string expression.
    ProcTypeError {
        /// The source code location for the non-string expression.
        expr_loc: AdsSrcLoc,
        /// The type of the expression.
        expr_type: ExprType,
    },
    /// Encountered an error while trying to fetch data from a file.
    SrcCacheError {
        /// The joined path for the source file that couldn't be fetched.
        path: Rc<str>,
        /// The source code location for the expression that determined the
        /// file to be fetched.
        path_loc: AdsSrcLoc,
        /// The error from the source cache.
        error: SrcCacheError,
    },
    /// Tried to switch to a processor that was doesn't exist in the simulated
    /// system.
    UnknownProc {
        /// The name of the non-existent processor.
        proc_name: Rc<str>,
        /// The source code location for the expression that evaluated to the
        /// unknown processor name.
        expr_loc: AdsSrcLoc,
        /// The list of processor names that do exist in the simulated system.
        valid_procs: Vec<Rc<str>>,
    },
    /// Tried to modify a variable that was never declared.
    UnknownVariable {
        /// The name of the undeclared variable.
        name: Rc<str>,
        /// The source code location for the unknown variable name.
        loc: AdsSrcLoc,
    },
    /// Tried to assign an expression of one type to an lvalue of a different
    /// type.
    VariableTypeError {
        /// The source code location for the expression to be assigned.
        expr_loc: AdsSrcLoc,
        /// The type of the expression.
        expr_type: ExprType,
        /// The source code location for the lvalue.
        lvalue_loc: AdsSrcLoc,
        /// The type of the lvalue.
        lvalue_type: ExprType,
    },
}

impl AdsError {
    /// Converts the error into a `SourceError`.
    pub fn to_source_error(self) -> SourceError {
        match self {
            Self::CannotMutateBuiltin { name, lvalue_loc } => {
                let message = "cannot change value of a builtin";
                let label = format!("cannot set value of `{name}` here");
                SourceError::new(lvalue_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&*lvalue_loc.context)
            }
            Self::CannotMutateImmutableVariable {
                name,
                lvalue_loc,
                decl_loc,
            } => {
                let message = "cannot change value of an immutable variable";
                let label1 =
                    format!("`{name}` was declared as immutable here");
                let label2 = format!("cannot set value of `{name}` here");
                let note = "To declare a mutable variable, use `var` instead \
                            of `let`";
                SourceError::new(lvalue_loc.primary(), message)
                    .with_label(decl_loc.primary(), label1)
                    .with_primary_label(label2)
                    .with_note(note)
                    .with_context(&*lvalue_loc.context)
            }
            Self::CannotMutateSymbol { name, lvalue_loc } => {
                let message = "cannot change value of a symbol table entry";
                let label = format!("cannot set value of `{name}` here");
                SourceError::new(lvalue_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&*lvalue_loc.context)
            }
            Self::ExprTypeError { context, error } => {
                error.to_source_error(&context.path).with_context(&*context)
            }
            Self::ParseError { context, error } => {
                error.to_source_error(&context.path).with_context(&*context)
            }
            Self::PathNotStatic { expr_loc, reason } => {
                let message = "source code path must be static";
                let label = "this expression isn't static";
                SourceError::new(expr_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&reason.context(&expr_loc.context.path))
                    .with_context(&*expr_loc.context)
            }
            Self::PathTypeError { expr_loc, expr_type } => {
                let message = format!(
                    "source code path must be of type {}, not {expr_type}",
                    ExprType::String
                );
                let label = format!("this has type {expr_type}");
                SourceError::new(expr_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&*expr_loc.context)
            }
            Self::ProcNotStatic { expr_loc, reason } => {
                let message = "processor name must be static";
                let label = "this expression isn't static";
                SourceError::new(expr_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&reason.context(&expr_loc.context.path))
                    .with_context(&*expr_loc.context)
            }
            Self::ProcTypeError { expr_loc, expr_type } => {
                let message = format!(
                    "processor name must be of type {}, not {expr_type}",
                    ExprType::String
                );
                let label = format!("this has type {expr_type}");
                SourceError::new(expr_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&*expr_loc.context)
            }
            Self::SrcCacheError { path, path_loc, error } => {
                let message = format!("error loading {path:?}: {error}");
                let label = format!("Tried to load {path:?} here");
                SourceError::new(path_loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&*path_loc.context)
            }
            Self::UnknownProc { proc_name, expr_loc, valid_procs } => {
                let message = format!("no such processor: {proc_name:?}");
                let note = format!(
                    "The available processors are: {}",
                    valid_procs
                        .iter()
                        .map(|name| format!("{name:?}"))
                        .collect::<Vec<_>>()
                        .join(", "),
                );
                SourceError::new(expr_loc.primary(), message)
                    .with_primary_label("")
                    .with_context(&*expr_loc.context)
                    .with_note(note)
            }
            Self::UnknownVariable { name, loc } => {
                let message = format!("no such variable: `{name}`");
                let label = "this was never declared";
                SourceError::new(loc.primary(), message)
                    .with_primary_label(label)
                    .with_context(&*loc.context)
            }
            Self::VariableTypeError {
                expr_loc,
                expr_type,
                lvalue_loc,
                lvalue_type,
            } => {
                let message = format!(
                    "cannot assign {expr_type} value to {lvalue_type} \
                     destination"
                );
                let label1 = format!("this has type {expr_type}");
                let label2 = format!("this has type {lvalue_type}");
                SourceError::new(expr_loc.primary(), message)
                    .with_primary_label(label1)
                    .with_label(lvalue_loc.primary(), label2)
                    .with_context(&*lvalue_loc.context)
            }
        }
    }
}

//===========================================================================//

/// An error that can occur while executing an Atma Debugger Script program.
#[derive(Debug)]
pub enum AdsRuntimeError {
    /// Failed an `assert` or executed an `error` command.
    AssertionFailed {
        /// The source code location for the assertion.
        loc: AdsSrcLoc,
        /// The error message.
        message: Rc<str>,
    },
    /// An error occurred while evaluating an expression at runtime.
    ExprEvalError {
        /// The context in which the evaluation error occurred.
        context: Rc<AdsSrcContext>,
        /// The evaluation error.
        error: ExprEvalError,
    },
    /// An external I/O error occurred during script execution.
    IoError {
        /// The source code location where the I/O operation was attempted.
        loc: AdsSrcLoc,
        /// The I/O error.
        error: io::Error,
    },
}

impl AdsRuntimeError {
    /// Converts the error into a `SourceError`.
    pub fn to_source_error(self) -> SourceError {
        match self {
            Self::AssertionFailed { loc, message } => {
                SourceError::new(loc.primary(), message)
                    .with_primary_label("")
                    .with_context(&*loc.context)
            }
            Self::ExprEvalError { context, error } => {
                error.to_source_error(&context.path).with_context(&*context)
            }
            Self::IoError { loc, error } => {
                let message = format!("I/O error: {error}");
                SourceError::new(loc.primary(), message)
                    .with_primary_label("")
                    .with_context(&*loc.context)
            }
        }
    }
}

//===========================================================================//
