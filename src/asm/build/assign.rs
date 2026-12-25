use super::super::env::{AsmDeclKind, AsmDeclValue, AsmTypeEnv};
use super::super::error::{AsmError, AsmResult};
use crate::error::{Errs, SrcSpan};
use crate::expr::{
    ExprBinOp, ExprEvalError, ExprNotStaticReason, ExprType, ExprTypeError,
    ExprValue,
};
use crate::obj::{ObjExpr, ObjExprOp};
use crate::parse::{
    AsmSetAst, AssignOpKind, CompoundIdAst, ExprAst, LValueAst, LValueAstNode,
};
use num_bigint::BigInt;
use std::rc::Rc;

//===========================================================================//

pub(super) fn assemble_assignment(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    set_ast: AsmSetAst,
) -> AsmResult<()> {
    let mut errs = Errs::<AsmError>::new();
    let mut assign = AssignData {
        env,
        variables,
        lvalue_span: set_ast.lvalue.span,
        op_span: set_ast.op.span,
        expr_span: set_ast.expression.span,
    };
    let (expr, expr_type, expr_static) =
        errs.with(assign.env.typecheck_expression(set_ast.expression));
    let expr_value = match expr_static {
        Ok(value) => AsmDeclValue::Static(value),
        Err(reason) => {
            errs.also(assign.env.check_for_inevitable_eval_error(&reason));
            AsmDeclValue::new_variable(assign.variables, expr, reason)
        }
    };
    let (dest, lvalue_type, old_value) = errs.with(typecheck_lvalue(
        assign.env,
        assign.variables,
        set_ast.lvalue,
        matches!(set_ast.op.kind, AssignOpKind::OpEquals(_)),
    ));
    if let Some(new_value) = errs.ok(typecheck_assign_op(
        &mut assign,
        lvalue_type,
        old_value,
        set_ast.op.kind,
        expr_type,
        expr_value,
    )) {
        errs.also(dest.perform_assignment(env, variables, new_value));
    }
    errs.result()
}

//===========================================================================//

enum OpsOr<T> {
    Static(T),
    Ops(Vec<ObjExprOp>, ExprNotStaticReason),
}

impl From<AsmDeclValue> for OpsOr<ExprValue> {
    fn from(decl_value: AsmDeclValue) -> Self {
        match decl_value {
            AsmDeclValue::Static(value) => Self::Static(value),
            AsmDeclValue::Variable(index, reason) => {
                Self::Ops(vec![ObjExprOp::GetValue(index)], reason)
            }
        }
    }
}

impl<T: ExprOpValues> OpsOr<T> {
    fn join(self, decl_value: AsmDeclValue) -> OpsOr<T::Joined> {
        match (self, decl_value) {
            (OpsOr::Static(values), AsmDeclValue::Static(value)) => {
                OpsOr::Static(values.join(value))
            }
            (Self::Static(values), AsmDeclValue::Variable(index, reason)) => {
                let mut ops = values.into_ops();
                ops.push(ObjExprOp::GetValue(index));
                OpsOr::Ops(ops, reason)
            }
            (Self::Ops(mut ops, reason), AsmDeclValue::Static(value)) => {
                ops.push(ObjExprOp::Push(value));
                OpsOr::Ops(ops, reason)
            }
            (
                Self::Ops(mut ops, old_reason),
                AsmDeclValue::Variable(index, new_reason),
            ) => {
                ops.push(ObjExprOp::GetValue(index));
                OpsOr::Ops(ops, old_reason.or(new_reason))
            }
        }
    }
}

trait ExprOpValues {
    type Joined;
    fn into_ops(self) -> Vec<ObjExprOp>;
    fn join(self, other: ExprValue) -> Self::Joined;
}

impl ExprOpValues for ExprValue {
    type Joined = (Self, ExprValue);
    fn into_ops(self) -> Vec<ObjExprOp> {
        vec![ObjExprOp::Push(self)]
    }
    fn join(self, other: ExprValue) -> Self::Joined {
        (self, other)
    }
}

impl<T: ExprOpValues> ExprOpValues for (T, ExprValue) {
    type Joined = (Self, ExprValue);
    fn into_ops(self) -> Vec<ObjExprOp> {
        let mut ops = self.0.into_ops();
        ops.push(ObjExprOp::Push(self.1));
        ops
    }
    fn join(self, other: ExprValue) -> Self::Joined {
        (self, other)
    }
}

impl ExprOpValues for Vec<ExprValue> {
    type Joined = Self;
    fn into_ops(self) -> Vec<ObjExprOp> {
        self.into_iter().map(ObjExprOp::Push).collect()
    }
    fn join(mut self, other: ExprValue) -> Self::Joined {
        self.push(other);
        self
    }
}

//===========================================================================//

fn typecheck_lvalue(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    lvalue_ast: LValueAst,
    get_value: bool,
) -> ((AsmAssignDest, ExprType, Option<AsmDeclValue>), Errs<AsmError>) {
    match lvalue_ast.node {
        LValueAstNode::Index(seq, bracket_span, index) => {
            typecheck_index_lvalue(
                env,
                variables,
                lvalue_ast.span,
                *seq,
                bracket_span,
                index,
                get_value,
            )
        }
        LValueAstNode::Memory(_) => {
            // Memory L-values don't parse in assembly source code.
            unreachable!()
        }
        LValueAstNode::Tuple(items) => typecheck_tuple_lvalue(
            env,
            variables,
            lvalue_ast.span,
            items,
            get_value,
        ),
        LValueAstNode::Variable(compound) => {
            typecheck_variable_lvalue(env, compound, get_value)
        }
        LValueAstNode::Wildcard => {
            typecheck_wildcard_lvalue(env, lvalue_ast.span, get_value)
        }
    }
}

fn typecheck_index_lvalue(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    lvalue_span: SrcSpan,
    seq_ast: LValueAst,
    bracket_span: SrcSpan,
    index_ast: ExprAst,
    get_value: bool,
) -> ((AsmAssignDest, ExprType, Option<AsmDeclValue>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let seq_span = seq_ast.span;
    let (seq_dest, seq_type, seq_value) =
        errs.with(typecheck_lvalue(env, variables, seq_ast, true));
    let index_span = index_ast.span;
    let (index_expr, index_type, index_static) =
        errs.with(env.typecheck_expression(index_ast));
    let index_value = match index_static.clone() {
        Ok(value) => AsmDeclValue::Static(value),
        Err(reason) => {
            AsmDeclValue::new_variable(variables, index_expr, reason)
        }
    };
    let (dest, item_type, item_value) = match (seq_type, index_type) {
        (ExprType::Undefined, _) | (_, ExprType::Undefined) => {
            (AsmAssignDest::Wildcard, ExprType::Undefined, None)
        }
        (ExprType::List(item_type), ExprType::Integer)
        | (ExprType::List(item_type), ExprType::Bottom) => {
            let (dest, item_value) =
                errs.with(typecheck_index_lvalue_list_item(
                    env,
                    variables,
                    lvalue_span,
                    seq_span,
                    seq_dest,
                    seq_value,
                    index_span,
                    index_value,
                    get_value,
                ));
            (dest, Rc::unwrap_or_clone(item_type), item_value)
        }
        (ExprType::Tuple(item_types), ExprType::Integer)
        | (ExprType::Tuple(item_types), ExprType::Bottom) => {
            errs.with(typecheck_index_lvalue_tuple_item(
                env,
                variables,
                lvalue_span,
                seq_span,
                seq_dest,
                item_types,
                seq_value,
                index_span,
                index_value,
                get_value,
            ))
        }
        (ExprType::List(_), index_type) | (ExprType::Tuple(_), index_type) => {
            errs.push(AsmError::ExprTypeError {
                context: env.current_src_context(),
                error: ExprTypeError::CannotUseTypeAsIndex {
                    index_span,
                    index_type,
                },
            });
            (AsmAssignDest::Wildcard, ExprType::Undefined, None)
        }
        (indexed_type, _) => {
            errs.push(AsmError::ExprTypeError {
                context: env.current_src_context(),
                error: ExprTypeError::CannotIndexIntoType {
                    bracket_span,
                    indexed_span: seq_span,
                    indexed_type,
                },
            });
            (AsmAssignDest::Wildcard, ExprType::Undefined, None)
        }
    };
    ((dest, item_type, item_value), errs)
}

#[allow(clippy::too_many_arguments)]
fn typecheck_index_lvalue_list_item(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    lvalue_span: SrcSpan,
    list_span: SrcSpan,
    list_dest: AsmAssignDest,
    list_value: Option<AsmDeclValue>,
    index_span: SrcSpan,
    index_value: AsmDeclValue,
    get_value: bool,
) -> ((AsmAssignDest, Option<AsmDeclValue>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let item_value =
        get_value.then_some(()).and_then(|()| {
            match OpsOr::from(list_value.clone()?).join(index_value.clone()) {
                OpsOr::Static((list, index)) => {
                    let items = list.unwrap_list();
                    let index = index.unwrap_int();
                    if index >= BigInt::ZERO
                        && index < BigInt::from(items.len())
                    {
                        let index = usize::try_from(index).unwrap();
                        Some(AsmDeclValue::Static(items[index].clone()))
                    } else {
                        errs.push(AsmError::StaticEvalError {
                            context: env.current_src_context(),
                            error: ExprEvalError::ListIndexOutOfBounds {
                                list_span,
                                list_length: items.len(),
                                index_span,
                                index_value: index.clone(),
                            },
                        });
                        None
                    }
                }
                OpsOr::Ops(mut ops, reason) => {
                    ops.push(ObjExprOp::ListIndex {
                        context: env.current_src_context(),
                        list_span,
                        index_span,
                    });
                    let expr = ObjExpr { ops, loc: env.make_loc(lvalue_span) };
                    Some(AsmDeclValue::new_variable(variables, expr, reason))
                }
            }
        });
    let dest = if let Some(list_value) = list_value {
        AsmAssignDest::IndexList(Box::new(IndexListDest {
            lvalue_span,
            list_span,
            list_dest,
            list_value,
            index_span,
            index_value,
        }))
    } else {
        AsmAssignDest::Wildcard
    };
    ((dest, item_value), errs)
}

#[allow(clippy::too_many_arguments)]
fn typecheck_index_lvalue_tuple_item(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    lvalue_span: SrcSpan,
    tuple_span: SrcSpan,
    tuple_dest: AsmAssignDest,
    item_types: Rc<[ExprType]>,
    tuple_value: Option<AsmDeclValue>,
    index_span: SrcSpan,
    index_value: AsmDeclValue,
    get_value: bool,
) -> ((AsmAssignDest, ExprType, Option<AsmDeclValue>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let (dest, item_type, item_value) = match index_value {
        AsmDeclValue::Static(index) => {
            let index = index.unwrap_int();
            if index >= BigInt::ZERO && index < BigInt::from(item_types.len())
            {
                let index = usize::try_from(index).unwrap();
                let old_value = get_value.then_some(()).and_then(|()| {
                    match tuple_value.as_ref()? {
                        AsmDeclValue::Static(tuple) => {
                            let items = tuple.clone().unwrap_tuple();
                            Some(AsmDeclValue::Static(items[index].clone()))
                        }
                        AsmDeclValue::Variable(var_index, reason) => {
                            Some(AsmDeclValue::new_variable(
                                variables,
                                ObjExpr {
                                    ops: vec![
                                        ObjExprOp::GetValue(*var_index),
                                        ObjExprOp::TupleItem(index),
                                    ],
                                    loc: env.make_loc(lvalue_span),
                                },
                                reason.clone(),
                            ))
                        }
                    }
                });
                let dest = if let Some(tuple_value) = tuple_value {
                    AsmAssignDest::IndexTuple(Box::new(IndexTupleDest {
                        lvalue_span,
                        tuple_dest,
                        tuple_value,
                        index,
                    }))
                } else {
                    AsmAssignDest::Wildcard
                };
                (dest, item_types[index].clone(), old_value)
            } else {
                errs.push(AsmError::ExprTypeError {
                    context: env.current_src_context(),
                    error: ExprTypeError::TupleIndexOutOfRange {
                        tuple_span,
                        item_types,
                        index_span,
                        index_value: index,
                    },
                });
                (AsmAssignDest::Wildcard, ExprType::Undefined, None)
            }
        }
        AsmDeclValue::Variable(_, reason) => {
            errs.push(AsmError::ExprTypeError {
                context: env.current_src_context(),
                error: ExprTypeError::TupleIndexNotStatic {
                    index_span,
                    reason,
                },
            });
            (AsmAssignDest::Wildcard, ExprType::Undefined, None)
        }
    };
    ((dest, item_type, item_value), errs)
}

fn typecheck_tuple_lvalue(
    env: &mut AsmTypeEnv,
    variables: &mut Vec<ObjExpr>,
    tuple_span: SrcSpan,
    tuple_items: Vec<LValueAst>,
    get_value: bool,
) -> ((AsmAssignDest, ExprType, Option<AsmDeclValue>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let num_items = tuple_items.len();
    let mut item_dests = Vec::<AsmAssignDest>::with_capacity(num_items);
    let mut item_types = Vec::<ExprType>::with_capacity(num_items);
    let mut item_values =
        Vec::<Option<AsmDeclValue>>::with_capacity(num_items);
    for item in tuple_items {
        let (item_dest, item_type, item_value) =
            errs.with(typecheck_lvalue(env, variables, item, get_value));
        item_dests.push(item_dest);
        item_types.push(item_type);
        item_values.push(item_value);
    }
    let dest =
        AsmAssignDest::Tuple(Box::new(TupleDest { tuple_span, item_dests }));
    let expr_type = ExprType::Tuple(Rc::from(item_types));
    let old_value = get_value.then_some(()).and_then(|()| {
        match item_values.into_iter().try_fold(
            OpsOr::Static(Vec::<ExprValue>::new()),
            |ops_or, item_value| Some(ops_or.join(item_value?)),
        ) {
            None => None,
            Some(OpsOr::Static(values)) => {
                Some(AsmDeclValue::Static(ExprValue::Tuple(Rc::from(values))))
            }
            Some(OpsOr::Ops(mut ops, reason)) => {
                ops.push(ObjExprOp::MakeTuple(num_items));
                Some(AsmDeclValue::new_variable(
                    variables,
                    ObjExpr { ops, loc: env.make_loc(tuple_span) },
                    reason,
                ))
            }
        }
    });
    ((dest, expr_type, old_value), errs)
}

fn typecheck_variable_lvalue(
    env: &mut AsmTypeEnv,
    compound: CompoundIdAst,
    get_value: bool,
) -> ((AsmAssignDest, ExprType, Option<AsmDeclValue>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    let (expr_type, old_value) = match env.look_up_decl(&compound.name) {
        Some(decl) => {
            match decl.kind {
                AsmDeclKind::Settable => {}
                AsmDeclKind::Rebindable | AsmDeclKind::Fixed => {
                    errs.push(AsmError::CannotModifyConstant {
                        name: compound.name.clone(),
                        lvalue_loc: env.make_loc(compound.span),
                        decl_loc: decl.id_loc.clone(),
                    });
                }
            }
            (decl.expr_type.clone(), get_value.then(|| decl.value.clone()))
        }
        None => {
            errs.push(AsmError::ExprTypeError {
                context: env.current_src_context(),
                error: ExprTypeError::UnknownIdentifier {
                    name: compound.name.clone(),
                    span: compound.span,
                },
            });
            (ExprType::Undefined, None)
        }
    };
    ((AsmAssignDest::Variable(compound.name), expr_type, old_value), errs)
}

fn typecheck_wildcard_lvalue(
    env: &mut AsmTypeEnv,
    wildcard_span: SrcSpan,
    get_value: bool,
) -> ((AsmAssignDest, ExprType, Option<AsmDeclValue>), Errs<AsmError>) {
    let mut errs = Errs::<AsmError>::new();
    if get_value {
        errs.push(AsmError::ExprTypeError {
            context: env.current_src_context(),
            error: ExprTypeError::WildcardAsValue { span: wildcard_span },
        });
    }
    ((AsmAssignDest::Wildcard, ExprType::Undefined, None), errs)
}

//===========================================================================//

struct AssignData<'a> {
    env: &'a mut AsmTypeEnv,
    variables: &'a mut Vec<ObjExpr>,
    lvalue_span: SrcSpan,
    op_span: SrcSpan,
    expr_span: SrcSpan,
}

impl<'a> AssignData<'a> {
    fn full_span(&self) -> SrcSpan {
        self.lvalue_span.merged_with(self.expr_span)
    }
}

//===========================================================================//

fn typecheck_assign_op(
    assign: &mut AssignData,
    lvalue_type: ExprType,
    old_value: Option<AsmDeclValue>,
    assign_op: AssignOpKind,
    expr_type: ExprType,
    expr_value: AsmDeclValue,
) -> AsmResult<AsmDeclValue> {
    let (result_span, result_type, result_value) = match assign_op {
        AssignOpKind::Equals => (assign.expr_span, expr_type, expr_value),
        AssignOpKind::OpEquals(binop_kind) => {
            let (binop, result_type) = ExprBinOp::typecheck(
                (assign.op_span, binop_kind),
                assign.lvalue_span,
                lvalue_type.clone(),
                assign.expr_span,
                expr_type,
            )
            .map_err(|errs| {
                errs.map(|error| AsmError::ExprTypeError {
                    context: assign.env.current_src_context(),
                    error,
                })
            })?;
            let result_value = if let Some(old_value) = old_value {
                assign_op_result_value(assign, binop, old_value, expr_value)?
            } else {
                // If `old_value` is not available, there must have been some
                // earlier error, so just use a (non-static) placeholder value.
                AsmDeclValue::new_variable(
                    assign.variables,
                    ObjExpr {
                        ops: vec![ObjExprOp::Push(ExprValue::FALSE)],
                        loc: assign.env.make_loc(assign.full_span()),
                    },
                    ExprNotStaticReason::TypeError,
                )
            };
            (assign.full_span(), result_type, result_value)
        }
    };
    if !result_type.is_subtype_of(&lvalue_type) {
        return Err(Errs::one(AsmError::VariableTypeError {
            expr_loc: assign.env.make_loc(result_span),
            expr_type: result_type,
            lvalue_loc: assign.env.make_loc(assign.lvalue_span),
            lvalue_type,
        }));
    }
    Ok(result_value)
}

fn assign_op_result_value(
    assign: &mut AssignData,
    binop: ExprBinOp,
    old_value: AsmDeclValue,
    expr_value: AsmDeclValue,
) -> AsmResult<AsmDeclValue> {
    let result_value = match OpsOr::from(old_value).join(expr_value) {
        OpsOr::Static((lhs_value, rhs_value)) => {
            match binop.evaluate(lhs_value.clone(), rhs_value.clone()) {
                Ok(value) => Ok(value),
                Err(binop_eval_error) => {
                    let error = binop_eval_error.into_expr_eval_error(
                        assign.op_span,
                        assign.lvalue_span,
                        assign.expr_span,
                    );
                    let reason =
                        ExprNotStaticReason::StaticEvalError { error };
                    let ops = vec![
                        ObjExprOp::Push(lhs_value),
                        ObjExprOp::Push(rhs_value),
                    ];
                    Err((ops, reason))
                }
            }
        }
        OpsOr::Ops(ops, reason) => Err((ops, reason)),
    };
    match result_value {
        Ok(value) => Ok(AsmDeclValue::Static(value)),
        Err((mut ops, reason)) => {
            assign.env.check_for_inevitable_eval_error(&reason)?;
            ops.push(ObjExprOp::BinOp {
                context: assign.env.current_src_context(),
                binop,
                op_span: assign.op_span,
                lhs_span: assign.lvalue_span,
                rhs_span: assign.expr_span,
            });
            let loc = assign.env.make_loc(assign.full_span());
            Ok(AsmDeclValue::new_variable(
                assign.variables,
                ObjExpr { ops, loc },
                reason,
            ))
        }
    }
}

//===========================================================================//

enum AsmAssignDest {
    IndexList(Box<IndexListDest>),
    IndexTuple(Box<IndexTupleDest>),
    Tuple(Box<TupleDest>),
    Variable(Rc<str>),
    Wildcard,
}

impl AsmAssignDest {
    fn perform_assignment(
        self,
        env: &mut AsmTypeEnv,
        variables: &mut Vec<ObjExpr>,
        new_value: AsmDeclValue,
    ) -> AsmResult<()> {
        match self {
            Self::IndexList(index_list_dest) => {
                Self::perform_index_list_assignment(
                    env,
                    variables,
                    *index_list_dest,
                    new_value,
                )
            }
            Self::IndexTuple(index_tuple_dest) => {
                Self::perform_index_tuple_assignment(
                    env,
                    variables,
                    *index_tuple_dest,
                    new_value,
                )
            }
            Self::Tuple(tuple_dest) => Self::perform_tuple_assignment(
                env,
                variables,
                *tuple_dest,
                new_value,
            ),
            Self::Variable(name) => {
                env.reassign_variable(name, new_value);
                Ok(())
            }
            Self::Wildcard => Ok(()),
        }
    }

    fn perform_index_list_assignment(
        env: &mut AsmTypeEnv,
        variables: &mut Vec<ObjExpr>,
        dest: IndexListDest,
        new_item_value: AsmDeclValue,
    ) -> AsmResult<()> {
        let value_or_ops = match OpsOr::from(new_item_value)
            .join(dest.list_value)
            .join(dest.index_value)
        {
            OpsOr::Static(((new_item, list), index)) => {
                let mut items = list.unwrap_list();
                let index = index.unwrap_int();
                if index >= BigInt::ZERO && index < BigInt::from(items.len()) {
                    let index = usize::try_from(index).unwrap();
                    Rc::make_mut(&mut items)[index] = new_item;
                    Ok(ExprValue::List(items))
                } else {
                    let reason = ExprNotStaticReason::StaticEvalError {
                        error: ExprEvalError::ListIndexOutOfBounds {
                            list_span: dest.list_span,
                            list_length: items.len(),
                            index_span: dest.index_span,
                            index_value: index.clone(),
                        },
                    };
                    env.check_for_inevitable_eval_error(&reason)?;
                    let ops = vec![
                        ObjExprOp::Push(new_item),
                        ObjExprOp::Push(ExprValue::List(items)),
                        ObjExprOp::Push(ExprValue::Integer(index)),
                    ];
                    Err((ops, reason))
                }
            }
            OpsOr::Ops(ops, reason) => Err((ops, reason)),
        };
        let new_list_value = match value_or_ops {
            Ok(value) => AsmDeclValue::Static(value),
            Err((mut ops, reason)) => {
                ops.push(ObjExprOp::SetListIndex {
                    context: env.current_src_context(),
                    list_span: dest.list_span,
                    index_span: dest.index_span,
                });
                let expr =
                    ObjExpr { ops, loc: env.make_loc(dest.lvalue_span) };
                AsmDeclValue::new_variable(variables, expr, reason)
            }
        };
        dest.list_dest.perform_assignment(env, variables, new_list_value)
    }

    fn perform_index_tuple_assignment(
        env: &mut AsmTypeEnv,
        variables: &mut Vec<ObjExpr>,
        dest: IndexTupleDest,
        new_item_value: AsmDeclValue,
    ) -> AsmResult<()> {
        let new_tuple_value =
            match OpsOr::from(new_item_value).join(dest.tuple_value) {
                OpsOr::Static((new_item, tuple)) => {
                    let mut items = tuple.unwrap_tuple();
                    Rc::make_mut(&mut items)[dest.index] = new_item;
                    AsmDeclValue::Static(ExprValue::Tuple(items))
                }
                OpsOr::Ops(mut ops, reason) => {
                    ops.push(ObjExprOp::SetTupleItem(dest.index));
                    let expr =
                        ObjExpr { ops, loc: env.make_loc(dest.lvalue_span) };
                    AsmDeclValue::new_variable(variables, expr, reason)
                }
            };
        dest.tuple_dest.perform_assignment(env, variables, new_tuple_value)
    }

    fn perform_tuple_assignment(
        env: &mut AsmTypeEnv,
        variables: &mut Vec<ObjExpr>,
        dest: TupleDest,
        new_tuple_value: AsmDeclValue,
    ) -> AsmResult<()> {
        let mut errs = Errs::<AsmError>::new();
        match new_tuple_value {
            AsmDeclValue::Static(tuple) => {
                let items = tuple.unwrap_tuple();
                debug_assert_eq!(items.len(), dest.item_dests.len());
                for (item, item_dest) in items.iter().zip(dest.item_dests) {
                    let decl_value = AsmDeclValue::Static(item.clone());
                    errs.also(
                        item_dest
                            .perform_assignment(env, variables, decl_value),
                    );
                }
            }
            AsmDeclValue::Variable(var_index, reason) => {
                for (item_index, item_dest) in
                    dest.item_dests.into_iter().enumerate()
                {
                    let decl_value = AsmDeclValue::new_variable(
                        variables,
                        ObjExpr {
                            ops: vec![
                                ObjExprOp::GetValue(var_index),
                                ObjExprOp::TupleItem(item_index),
                            ],
                            loc: env.make_loc(dest.tuple_span),
                        },
                        reason.clone(),
                    );
                    errs.also(
                        item_dest
                            .perform_assignment(env, variables, decl_value),
                    );
                }
            }
        }
        errs.result()
    }
}

//===========================================================================//

struct IndexListDest {
    lvalue_span: SrcSpan,
    list_span: SrcSpan,
    list_dest: AsmAssignDest,
    list_value: AsmDeclValue,
    index_span: SrcSpan,
    index_value: AsmDeclValue,
}

struct IndexTupleDest {
    lvalue_span: SrcSpan,
    tuple_dest: AsmAssignDest,
    tuple_value: AsmDeclValue,
    index: usize,
}

struct TupleDest {
    tuple_span: SrcSpan,
    item_dests: Vec<AsmAssignDest>,
}

//===========================================================================//
