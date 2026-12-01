use super::error::{AdsSrcContext, AdsSrcLoc};
use crate::bus::WatchKind;
use crate::error::SrcSpan;
use crate::expr::{ExprBinOp, ExprOp, ExprUnOp, ExprValue, Template};
use std::rc::Rc;

//===========================================================================//

#[derive(Debug)]
pub(crate) enum AdsInstruction {
    /// Pops the top two values from the value stack, calls the
    /// second-from-the-top value with the topmost value as an argument, then
    /// pushes the result onto the value stack.
    Apply {
        /// The source code context in which the operation appeared.
        context: Rc<AdsSrcContext>,
        /// The span of byte offsets within the context where the function
        /// argument(s) appeared.
        arg_span: SrcSpan,
    },
    /// Pops the top two values from the value stack, evaluates the specified
    /// binary operation using the second-from-the-top value as the left-hand
    /// side and the topmost value as the right-hand side, then pushes the
    /// result onto the value stack.
    BinOp {
        /// The source code context in which the operation appeared.
        context: Rc<AdsSrcContext>,
        /// The binary operator.
        binop: ExprBinOp,
        /// The span of byte offsets within the context where the operator
        /// appeared.
        op_span: SrcSpan,
        /// The span of byte offsets within the context where the
        /// left-hand-side subexpression appeared.
        lhs_span: SrcSpan,
        /// The span of byte offsets within the context where the
        /// right-hand-side subexpression appeared.
        rhs_span: SrcSpan,
    },
    /// Pops the top value from the value stack (which must be a boolean).  If
    /// the value is true, adds the given offset to the ADS program counter.
    BranchIf(isize),
    /// Pops the top value from the value stack (which must be a boolean).  If
    /// the value is false, adds the given offset to the ADS program counter.
    BranchUnless(isize),
    /// Pops the top value from the value stack (which must be a string) and
    /// exits the program using that string as an error message.
    Error {
        /// The source code location for the error message expression.
        loc: AdsSrcLoc,
    },
    /// Exits the program successfully.
    Exit,
    /// Pops the top value from the value stack (which must be a tuple), and
    /// pushes its elements onto the stack, such that the last element of the
    /// tuple ends up as the top element on the stack.
    ExpandTuple,
    /// Pops the top value from the value stack (which must be a tuple), and
    /// pushes its elements onto the stack in reverse order, such that the
    /// first element of the tuple ends up as the top element on the stack.
    ExpandTupleRev,
    /// Pops the top two values from the value stack, and uses the topmost
    /// value (which must be an integer) as an index into the
    /// second-from-the-top value (which must be a list), then pushes that list
    /// element back onto the stack. If the index value is out of range, an ADS
    /// runtime error will occur.
    GetListIndex {
        /// The source code context in which the operation appeared.
        context: Rc<AdsSrcContext>,
        /// The span of byte offsets within the context where the list
        /// subexpression appeared.
        list_span: SrcSpan,
        /// The span of byte offsets within the context where the index
        /// subexpression appeared.
        index_span: SrcSpan,
    },
    /// Pops the top value from the value stack (which must be an integer or
    /// label), then reads a byte from the simulated processor's memory bus at
    /// that address, and pushes that byte onto the value stack.
    GetMemory,
    /// Pushes the integer value of the simulated processsor's program counter
    /// onto the stack.
    GetPc,
    /// Pushes the integer value of the specified register in the simulated
    /// processsor onto the stack.
    GetRegister(&'static str),
    /// Pops the top value from the value stack (which must be a tuple), gets
    /// the specified item from that tuple, then pushes that item onto the
    /// value stack.
    GetTupleItem(usize),
    /// Copies the value at the specified offset from the start of the
    /// specified frame in the call stack, and pushes the copied value onto the
    /// stack.
    GetValue(AdsFrameRef, usize),
    /// Pops the top value from the value stack, interpolates it into the
    /// specified template, and pushes the resulting string onto the value
    /// stack.
    Interpolate(Template),
    /// Adds the given offset to the ADS program counter.
    Jump(isize),
    /// Pops the specified number of values from the value stack (which must
    /// all have the same type), packs them into a list (with the topmost value
    /// last), then pushes that list onto the value stack.
    MakeList(usize),
    /// Pops the specified number of values from the value stack, packs them
    /// into a tuple (with the topmost value last), then pushes that tuple onto
    /// the value stack.
    MakeTuple(usize),
    /// Pops a handler from the handler stack, and removes its breakpoint from
    /// the simulated processsor if it was the last handler for that
    /// breakpoint.
    PopHandler,
    /// Pops a value from the value stack and discards it.
    PopValue,
    /// Pops the top value from the value stack and prints it to stdout.
    Print {
        /// The source code location for the printed expression.
        loc: AdsSrcLoc,
    },
    /// Pops the top value from the value stack and uses it as the argument for
    /// the specified breakpoint kind to set a breakpoint for the simulated
    /// processor, and pushes a new handler onto the handler stack for that
    /// breakpoint that will jumps to the ADS instruction relative to this one
    /// when the breakpoint is reached.
    PushHandler(WatchKind, isize),
    /// Pushes a value onto the value stack.
    PushValue(ExprValue),
    /// Returns from the current breakpoint handler.
    Return,
    /// Rotates the top N values of the value stack by M positions to the right
    /// (or to the left if M is negative).
    RotateValues(usize, isize),
    /// Pops the top three values from the value stack, and uses the topmost
    /// value (which must be an integer) as an index into the
    /// second-from-the-top value (which must be a list), then replaces that
    /// list element with the third-from-the-top-value before pushing the list
    /// back onto the stack. If the index value is out of range, an ADS runtime
    /// error will occur.
    SetListIndex {
        /// The source code context in which the operation appeared.
        context: Rc<AdsSrcContext>,
        /// The span of byte offsets within the context where the list
        /// subexpression appeared.
        list_span: SrcSpan,
        /// The span of byte offsets within the context where the index
        /// subexpression appeared.
        index_span: SrcSpan,
    },
    /// Pops the top two values from the value stack, then writes a byte to the
    /// simulated processor's memory bus, using the topmost value (which must
    /// be an integer or label) as the address, and the second-from-the-top
    /// value (which must be an integer) as the data to write.
    SetMemory,
    /// Pops a value from the value stack (which must be an integer), and sets
    /// the simulated processsor's program counter to that value.
    SetPc,
    /// Selects the processor with the specified name to be the currently
    /// selected processor.
    SetProc(Rc<str>),
    /// Pops a value from the value stack (which must be an integer), and sets
    /// the value of the specified register in the simulated processsor to the
    /// popped value.
    SetRegister(&'static str),
    /// Pops the top two values from the value stack, and replaces the
    /// specified item in the topmost value (which must be a tuple) with the
    /// second-from-the-top value before pushing the tuple back onto the stack.
    SetTupleItem(usize),
    /// Pops a value from the value stack, then sets the value at the specified
    /// offset from the start of the specified call frame to the popped value.
    SetValue(AdsFrameRef, usize),
    /// Advances the simulated processor by one instruction.
    Step,
    /// Pops the top two values from the value stack, and uses the topmost
    /// value (which must be an integer) as an index into the
    /// second-from-the-top value (which must be a list).  Replaces the item at
    /// that index with a placeholder value, then pushes the taken item, the
    /// modified sequence, and the index back onto the stack. If the index
    /// value is out of range, an ADS runtime error will occur.
    TakeListIndex {
        /// The source code context in which the operation appeared.
        context: Rc<AdsSrcContext>,
        /// The span of byte offsets within the context where the list
        /// subexpression appeared.
        list_span: SrcSpan,
        /// The span of byte offsets within the context where the index
        /// subexpression appeared.
        index_span: SrcSpan,
    },
    /// Pops the top value from the value stack (which must be a tuple),
    /// replaces the specified item from that tuple with a placeholder value,
    /// then pushes the taken item and the modified tuple back onto the value
    /// stack.
    TakeTupleItem(usize),
    /// Re[laces the value at the specified offset from the start of the
    /// specified frame in the call stack with a placeholder value, and pushes
    /// the taken value onto the stack.
    TakeValue(AdsFrameRef, usize),
    /// Pops the top value from the value stack, evaluates the specified unary
    /// operation using that value, then pushes the result onto the value
    /// stack.
    UnOp {
        /// The source code context in which the operation appeared.
        context: Rc<AdsSrcContext>,
        /// The unary operator.
        unop: ExprUnOp,
        /// The span of byte offsets within the context where the operator
        /// appeared.
        op_span: SrcSpan,
        /// The span of byte offsets within the context where the argument
        /// subexpression appeared.
        arg_span: SrcSpan,
    },
}

impl ExprOp for AdsInstruction {
    fn interpolate(template: Template) -> Self {
        Self::Interpolate(template)
    }

    fn literal(value: ExprValue) -> Self {
        Self::PushValue(value)
    }

    fn make_list(num_items: usize) -> Self {
        Self::MakeList(num_items)
    }

    fn make_tuple(num_items: usize) -> Self {
        Self::MakeTuple(num_items)
    }

    fn memory_read() -> Self {
        Self::GetMemory
    }

    fn skip(offset: usize) -> Self {
        Self::Jump(offset as isize)
    }

    fn skip_if(offset: usize) -> Self {
        Self::BranchIf(offset as isize)
    }

    fn skip_unless(offset: usize) -> Self {
        Self::BranchUnless(offset as isize)
    }

    fn tuple_item(index: usize) -> Self {
        Self::GetTupleItem(index)
    }
}

//===========================================================================//

/// A reference to a lexical handler frame; zero for the current lexical frame,
/// 1 for the innermost enclosing lexical frame, etc.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct AdsFrameRef(pub usize);

//===========================================================================//
