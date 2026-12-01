use crate::expr::VarNotStaticContext;
use crate::obj::ObjExpr;

//===========================================================================//

/// Represents a value in a linker configuration that may be variable or
/// static.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ConfigVariableOr<T> {
    /// The value will come from the linker config variable at this index.
    Variable(usize),
    /// The value is statically known.
    Static(T),
}

impl<T> ConfigVariableOr<T> {
    pub(crate) fn new_variable(
        vars: &mut Vec<ObjExpr>,
        expr: ObjExpr,
    ) -> Self {
        let index = vars.len();
        vars.push(expr);
        Self::Variable(index)
    }
}

impl<T: Default> Default for ConfigVariableOr<T> {
    fn default() -> Self {
        Self::Static(T::default())
    }
}

//===========================================================================//

/// Like `ConfigVariableOr`, but also tracks context, in the variable case, for
/// why the variable isn't static.
#[derive(Clone)]
pub(super) enum ConfigVarContextOr<T> {
    Variable(usize, VarNotStaticContext),
    Static(T),
}

impl<T> ConfigVarContextOr<T> {
    pub(super) fn new_variable(
        vars: &mut Vec<ObjExpr>,
        expr: ObjExpr,
        context: VarNotStaticContext,
    ) -> Self {
        let index = vars.len();
        vars.push(expr);
        Self::Variable(index, context)
    }

    pub(super) fn map_static<U, F: FnOnce(T) -> U>(
        self,
        func: F,
    ) -> ConfigVarContextOr<U> {
        match self {
            Self::Variable(index, context) => {
                ConfigVarContextOr::Variable(index, context)
            }
            Self::Static(value) => ConfigVarContextOr::Static(func(value)),
        }
    }
}

impl<T: Copy> ConfigVarContextOr<T> {
    pub(super) fn copied_without_context(&self) -> ConfigVariableOr<T> {
        match self {
            Self::Variable(index, _) => ConfigVariableOr::Variable(*index),
            Self::Static(value) => ConfigVariableOr::Static(*value),
        }
    }
}

impl<T: Default> Default for ConfigVarContextOr<T> {
    fn default() -> Self {
        Self::Static(T::default())
    }
}

//===========================================================================//
