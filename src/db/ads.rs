use super::error::{AdsResult, AdsRuntimeError};
use super::inst::{AdsFrameRef, AdsInstruction};
use super::prog::AdsProgram;
use crate::addr::Addr;
use crate::bus::WatchId;
use crate::error::SrcCache;
use crate::expr::{ExprEvalError, ExprLabel, ExprValue};
use crate::parse::SymbolTable;
use crate::proc::SimBreak;
use crate::system::SimSystem;
use num_bigint::BigInt;
use std::collections::HashMap;
use std::io::Write;
use std::rc::Rc;

//===========================================================================//

struct CallFrame {
    /// The index into the call stack for the frame that lexically encloses
    /// this handler's declaration, or `None` if this call is to a handler that
    /// was declared in the global frame.
    parent_index: Option<usize>,
    /// The index into the value stack for the first local variable native to
    /// this call frame.
    frame_start: usize,
    /// The ADS program counter for the first instruction that should be
    /// executed after returning from this handler call.
    return_address: usize,
}

//===========================================================================//

struct HandlerData {
    /// The index into the call stack for the frame that lexically encloses
    /// this handler's declaration, or `None` if this handler was declared in
    /// the global frame.
    parent_index: Option<usize>,
    /// The ADS program counter for the first instruction that should be
    /// executed when the handler is invoked.
    destination_address: usize,
}

//===========================================================================//

/// An in-progress execution of an Atma Debugger Script program.
pub struct AdsEnvironment<W> {
    system: SimSystem,
    program: AdsProgram,
    pc: usize,
    value_stack: Vec<ExprValue>,
    call_stack: Vec<CallFrame>,
    handler_stack: Vec<WatchId>,
    handlers: HashMap<WatchId, Vec<HandlerData>>,
    output: W,
}

impl<W: Write> AdsEnvironment<W> {
    /// Creates a new execution of the given program.
    pub fn create(
        cache: &mut dyn SrcCache,
        src_path: Rc<str>,
        source: &str,
        system: SimSystem,
        symbols: &SymbolTable,
        output: W,
    ) -> AdsResult<Self> {
        let program = AdsProgram::compile_source(
            cache, src_path, source, &system, symbols,
        )?;
        Ok(Self {
            system,
            program,
            pc: 0,
            value_stack: Vec::new(),
            call_stack: Vec::new(),
            handler_stack: Vec::new(),
            handlers: HashMap::new(),
            output,
        })
    }

    /// Executes the next instruction in the program.
    ///
    /// Returns `Ok(true)` if execution is finished, or `Ok(false)` if
    /// execution should continue, or `Err(...)` if an error occurs.
    pub fn step(&mut self) -> Result<bool, AdsRuntimeError> {
        match &self.program.instructions[self.pc] {
            AdsInstruction::Apply { context, arg_span } => {
                debug_assert!(self.value_stack.len() >= 2);
                let rhs = self.value_stack.pop().unwrap();
                let lhs = self.value_stack.pop().unwrap();
                match lhs.unwrap_func().call(rhs) {
                    Ok(result) => self.value_stack.push(result),
                    Err(error) => {
                        return Err(AdsRuntimeError::ExprEvalError {
                            context: context.clone(),
                            error: ExprEvalError::FuncEvalError {
                                arg_span: *arg_span,
                                error,
                            },
                        });
                    }
                }
            }
            AdsInstruction::BinOp {
                context,
                binop,
                op_span,
                lhs_span,
                rhs_span,
            } => {
                debug_assert!(self.value_stack.len() >= 2);
                let rhs = self.value_stack.pop().unwrap();
                let lhs = self.value_stack.pop().unwrap();
                match binop.evaluate(lhs, rhs) {
                    Ok(value) => self.value_stack.push(value),
                    Err(error) => {
                        return Err(AdsRuntimeError::ExprEvalError {
                            context: context.clone(),
                            error: error.into_expr_eval_error(
                                *op_span, *lhs_span, *rhs_span,
                            ),
                        });
                    }
                }
            }
            AdsInstruction::BranchIf(offset) => {
                if self.value_stack.pop().unwrap().unwrap_bool() {
                    return self.jump(*offset);
                }
            }
            AdsInstruction::BranchUnless(offset) => {
                if !self.value_stack.pop().unwrap().unwrap_bool() {
                    return self.jump(*offset);
                }
            }
            AdsInstruction::Error { loc } => {
                let message = self.value_stack.pop().unwrap().unwrap_str();
                return Err(AdsRuntimeError::AssertionFailed {
                    loc: loc.clone(),
                    message,
                });
            }
            AdsInstruction::Exit => return Ok(true),
            AdsInstruction::ExpandTuple => {
                let values = self.value_stack.pop().unwrap().unwrap_tuple();
                self.value_stack.extend(values.iter().cloned());
            }
            AdsInstruction::ExpandTupleRev => {
                let values = self.value_stack.pop().unwrap().unwrap_tuple();
                self.value_stack.extend(values.iter().rev().cloned());
            }
            AdsInstruction::GetListIndex {
                context,
                list_span,
                index_span,
            } => {
                debug_assert!(self.value_stack.len() >= 2);
                let index = self.value_stack.pop().unwrap().unwrap_int();
                let list = self.value_stack.pop().unwrap().unwrap_list();
                if index < BigInt::ZERO || index >= BigInt::from(list.len()) {
                    return Err(AdsRuntimeError::ExprEvalError {
                        context: context.clone(),
                        error: ExprEvalError::ListIndexOutOfBounds {
                            list_span: *list_span,
                            list_length: list.len(),
                            index_span: *index_span,
                            index_value: index,
                        },
                    });
                }
                let item = list[usize::try_from(index).unwrap()].clone();
                self.value_stack.push(item);
            }
            AdsInstruction::GetMemory => {
                let addr = self.pop_address_value();
                let data = self.system.peek_byte(addr);
                self.value_stack.push(ExprValue::Integer(BigInt::from(data)));
            }
            AdsInstruction::GetPc => {
                let value = self.system.pc();
                self.value_stack.push(ExprValue::Integer(BigInt::from(value)));
            }
            AdsInstruction::GetRegister(name) => {
                let value = self.system.get_register(name).unwrap();
                self.value_stack.push(ExprValue::Integer(BigInt::from(value)));
            }
            &AdsInstruction::GetTupleItem(index) => {
                let tuple = self.value_stack.pop().unwrap().unwrap_tuple();
                self.value_stack.push(tuple[index].clone());
            }
            &AdsInstruction::GetValue(frame_ref, index) => {
                let start = self.frame_start(frame_ref);
                let value = self.value_stack[start + index].clone();
                self.value_stack.push(value);
            }
            AdsInstruction::Interpolate(template) => {
                let arg = self.value_stack.pop().unwrap();
                let string = template.format(arg).unwrap();
                self.value_stack.push(ExprValue::String(string));
            }
            AdsInstruction::Jump(offset) => {
                return self.jump(*offset);
            }
            &AdsInstruction::MakeList(num_items) => {
                debug_assert!(self.value_stack.len() >= num_items);
                let start = self.value_stack.len() - num_items;
                let items = self.value_stack.split_off(start);
                self.value_stack.push(ExprValue::List(Rc::from(items)));
            }
            &AdsInstruction::MakeTuple(num_items) => {
                debug_assert!(self.value_stack.len() >= num_items);
                let start = self.value_stack.len() - num_items;
                let items = self.value_stack.split_off(start);
                self.value_stack.push(ExprValue::Tuple(Rc::from(items)));
            }
            AdsInstruction::PopHandler => {
                debug_assert!(!self.handler_stack.is_empty());
                let id = self.handler_stack.pop().unwrap();
                debug_assert!(self.handlers.contains_key(&id));
                let handlers = self.handlers.get_mut(&id).unwrap();
                debug_assert!(!handlers.is_empty());
                handlers.pop();
                if handlers.is_empty() {
                    self.handlers.remove(&id);
                    self.system.unwatch(id);
                }
            }
            AdsInstruction::PopValue => {
                debug_assert!(!self.value_stack.is_empty());
                self.value_stack.pop();
            }
            AdsInstruction::Print { loc } => {
                let value = self.value_stack.pop().unwrap();
                writeln!(self.output, "{}", value).map_err(|error| {
                    AdsRuntimeError::IoError { loc: loc.clone(), error }
                })?;
            }
            &AdsInstruction::PushHandler(kind, offset) => {
                let parent_index = if self.call_stack.is_empty() {
                    None
                } else {
                    Some(self.call_stack.len() - 1)
                };
                let destination_address = self.destination(offset);
                let data = HandlerData { parent_index, destination_address };
                // TODO: If top of stack is a label with symbol provenance, use
                // watch_label here rather than watch_address.
                let addr = self.pop_address_value();
                let id = self.system.watch_address(addr, kind);
                self.handlers.entry(id).or_default().push(data);
                self.handler_stack.push(id);
            }
            AdsInstruction::PushValue(value) => {
                self.value_stack.push(value.clone());
            }
            AdsInstruction::Return => {
                self.pc = self.call_stack.pop().unwrap().return_address;
                if self.system.is_mid_instruction() {
                    return Ok(self.step_processor());
                }
                return Ok(false);
            }
            &AdsInstruction::RotateValues(count, by) => {
                debug_assert!(self.value_stack.len() >= count);
                let start = self.value_stack.len() - count;
                let slice = &mut self.value_stack[start..];
                if by < 0 {
                    slice.rotate_left(0usize.strict_sub_signed(by));
                } else {
                    slice.rotate_right(0usize.strict_add_signed(by));
                }
            }
            AdsInstruction::SetListIndex {
                context,
                list_span,
                index_span,
            } => {
                debug_assert!(self.value_stack.len() >= 3);
                let index = self.value_stack.pop().unwrap().unwrap_int();
                let mut list = self.value_stack.pop().unwrap().unwrap_list();
                let item = self.value_stack.pop().unwrap();
                if index < BigInt::ZERO || index >= BigInt::from(list.len()) {
                    return Err(AdsRuntimeError::ExprEvalError {
                        context: context.clone(),
                        error: ExprEvalError::ListIndexOutOfBounds {
                            list_span: *list_span,
                            list_length: list.len(),
                            index_span: *index_span,
                            index_value: index,
                        },
                    });
                }
                let index = usize::try_from(index).unwrap();
                Rc::make_mut(&mut list)[index] = item;
                self.value_stack.push(ExprValue::List(list));
            }
            AdsInstruction::SetMemory => {
                let addr = self.pop_address_value();
                let data = self.value_stack.pop().unwrap().unwrap_int();
                let data = u8::try_from(data & BigInt::from(0xff)).unwrap();
                self.system.write_byte(addr, data);
            }
            AdsInstruction::SetPc => {
                let addr = self.pop_address_value();
                self.system.set_pc(addr);
            }
            AdsInstruction::SetProc(proc_name) => {
                self.system.select_processor(proc_name);
            }
            &AdsInstruction::SetRegister(name) => {
                let value = self.pop_u32_value();
                self.system.set_register(name, value);
            }
            &AdsInstruction::SetTupleItem(index) => {
                let mut tuple = self.value_stack.pop().unwrap().unwrap_tuple();
                let item = self.value_stack.pop().unwrap();
                Rc::make_mut(&mut tuple)[index] = item;
                self.value_stack.push(ExprValue::Tuple(tuple));
            }
            &AdsInstruction::SetValue(frame_ref, index) => {
                let start = self.frame_start(frame_ref);
                let value = self.value_stack.pop().unwrap();
                self.value_stack[start + index] = value;
            }
            AdsInstruction::Step => {
                let pc = self.system.pc();
                let digits = self.system.bit_width().hex_digits();
                let instruction = self.system.disassemble(self.system.pc()).1;
                eprintln!("${pc:0digits$x} | {instruction}");
                self.pc += 1;
                return Ok(self.step_processor());
            }
            AdsInstruction::TakeListIndex {
                context,
                list_span,
                index_span,
            } => {
                debug_assert!(self.value_stack.len() >= 2);
                let index = self.value_stack.pop().unwrap().unwrap_int();
                let mut list = self.value_stack.pop().unwrap().unwrap_list();
                if index < BigInt::ZERO || index >= BigInt::from(list.len()) {
                    return Err(AdsRuntimeError::ExprEvalError {
                        context: context.clone(),
                        error: ExprEvalError::ListIndexOutOfBounds {
                            list_span: *list_span,
                            list_length: list.len(),
                            index_span: *index_span,
                            index_value: index,
                        },
                    });
                }
                let item = std::mem::replace(
                    &mut Rc::make_mut(&mut list)
                        [usize::try_from(&index).unwrap()],
                    ExprValue::FALSE,
                );
                self.value_stack.push(item);
                self.value_stack.push(ExprValue::List(list));
                self.value_stack.push(ExprValue::Integer(index));
            }
            &AdsInstruction::TakeTupleItem(index) => {
                let mut tuple = self.value_stack.pop().unwrap().unwrap_tuple();
                let item = std::mem::replace(
                    &mut Rc::make_mut(&mut tuple)[index],
                    ExprValue::FALSE,
                );
                self.value_stack.push(item);
                self.value_stack.push(ExprValue::Tuple(tuple));
            }
            &AdsInstruction::TakeValue(frame_ref, index) => {
                let start = self.frame_start(frame_ref);
                let value = std::mem::replace(
                    &mut self.value_stack[start + index],
                    ExprValue::FALSE,
                );
                self.value_stack.push(value);
            }
            AdsInstruction::UnOp { context, unop, op_span, arg_span } => {
                debug_assert!(!self.value_stack.is_empty());
                let arg = self.value_stack.pop().unwrap();
                match unop.evaluate(arg) {
                    Ok(value) => self.value_stack.push(value),
                    Err(error) => {
                        return Err(AdsRuntimeError::ExprEvalError {
                            context: context.clone(),
                            error: error
                                .into_expr_eval_error(*op_span, *arg_span),
                        });
                    }
                }
            }
        }
        self.pc += 1;
        Ok(false)
    }

    /// Steps the current processor forward by one instruction, then returns
    /// true if the processor is now halted, false otherwise.
    fn step_processor(&mut self) -> bool {
        match self.system.step() {
            Ok(()) => false,
            Err(SimBreak::Watchpoint(kind, id)) => {
                eprintln!("{kind:?} watchpoint reached");
                debug_assert!(self.handlers.contains_key(&id));
                let handlers = self.handlers.get(&id).unwrap();
                debug_assert!(!handlers.is_empty());
                let data = handlers.last().unwrap();
                self.call_stack.push(CallFrame {
                    parent_index: data.parent_index,
                    frame_start: self.value_stack.len(),
                    return_address: self.pc,
                });
                self.pc = data.destination_address;
                false
            }
            Err(SimBreak::HaltOpcode(mnemonic, opcode)) => {
                eprintln!("Halted by {mnemonic} opcode ${opcode:02x}");
                true
            }
        }
    }

    fn jump(&mut self, offset: isize) -> Result<bool, AdsRuntimeError> {
        self.pc = self.destination(offset);
        Ok(false)
    }

    fn destination(&self, offset: isize) -> usize {
        let base = self.pc + 1;
        if offset < 0 {
            base - (-offset) as usize
        } else {
            base + offset as usize
        }
    }

    fn pop_address_value(&mut self) -> Addr {
        match self.value_stack.pop().unwrap() {
            ExprValue::Integer(bigint) => Addr::wrap_bigint(&bigint),
            ExprValue::Label(ExprLabel::AddrAbsolute { address, .. }) => {
                Addr::wrap_bigint(&address)
            }
            _ => unreachable!(),
        }
    }

    fn pop_u32_value(&mut self) -> u32 {
        let int_value = self.value_stack.pop().unwrap().unwrap_int();
        u32::try_from(int_value & BigInt::from(0xffffffffu32)).unwrap()
    }

    fn frame_start(&self, frame_ref: AdsFrameRef) -> usize {
        let mut call_frame: Option<&CallFrame> = self.call_stack.last();
        for _ in 0..frame_ref.0 {
            call_frame = call_frame
                .unwrap()
                .parent_index
                .map(|index| &self.call_stack[index]);
        }
        match call_frame {
            None => 0,
            Some(frame) => frame.frame_start,
        }
    }
}

//===========================================================================//

#[cfg(test)]
mod tests {
    use super::{AdsEnvironment, SimSystem};
    use crate::error::StrSrcCache;
    use crate::parse::SymbolTable;
    use std::rc::Rc;

    fn make_env<'a>(
        source: &str,
        output: &'a mut Vec<u8>,
    ) -> AdsEnvironment<&'a mut Vec<u8>> {
        let mut cache = StrSrcCache::new();
        let path = Rc::<str>::from("input");
        let system = SimSystem::with_nop_cpu();
        let symbols = SymbolTable::default();
        AdsEnvironment::create(
            &mut cache, path, source, system, &symbols, output,
        )
        .unwrap()
    }

    #[test]
    fn empty_program_finishes_in_one_step() {
        let mut output = Vec::<u8>::new();
        let mut ads = make_env("", &mut output);
        assert!(matches!(ads.step(), Ok(true)));
        assert_eq!(String::from_utf8(output).unwrap(), "");
    }
}

//===========================================================================//
