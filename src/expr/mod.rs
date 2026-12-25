//! Facilities for manipulating expression types and values.

mod binop;
mod builtin;
mod check;
mod declare;
mod env;
mod error;
mod func;
mod label;
mod template;
mod unop;
mod value;

pub(crate) use binop::ExprBinOp;
pub(crate) use builtin::make_global_builtin_values;
pub(crate) use check::ExprCompiler;
pub(crate) use declare::DeclareEnv;
pub use declare::DeclareError;
pub use env::ExprEvalEnv;
pub(crate) use env::{ExprOp, ExprTypeEnv};
pub(crate) use error::ExprStatic;
pub use error::{
    ExprEvalError, ExprNotStaticContext, ExprNotStaticReason, ExprTypeError,
    ExprTypeResult, VarNotStaticContext,
};
pub use func::{ExprFunc, ExprFuncEvalError};
pub(crate) use label::SubtractLabelsError;
pub use label::{ExprLabel, ExprSymbolProvenance};
pub use template::{Template, TemplateParseError};
pub(crate) use unop::ExprUnOp;
pub use value::{ExprType, ExprValue};

//===========================================================================//
