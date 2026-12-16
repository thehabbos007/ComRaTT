use core::fmt;

use crate::bytecode::{Function, Op};

pub trait WasmBackend {
    fn call(&mut self, fn_idx: u32, args: &[i32]) -> i32;
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    I32(i32),
    Bool(bool),
    Unit,
    Clock(u64),
    Thunk {
        fun_idx: u32,
        captures: Box<[Value]>,
        clock: u64,
    },
    Wait {
        channel_idx: u16,
    },
    Tuple(Box<[Value]>),
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::I32(n) => write!(f, "{n}"),
            Value::Bool(b) => write!(f, "{b}"),
            Value::Unit => write!(f, "()"),
            Value::Clock(mask) => write!(f, "<clock 0x{mask:x}>"),
            Value::Thunk { fun_idx, clock, .. } => write!(f, "<thunk #{fun_idx} @ 0x{clock:x}>"),
            Value::Wait { channel_idx } => write!(f, "<wait ch#{channel_idx}>"),
            Value::Tuple(elems) => {
                write!(f, "(")?;
                for (i, e) in elems.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{e}")?;
                }
                write!(f, ")")
            }
        }
    }
}

impl Value {
    pub fn as_i32(&self) -> i32 {
        match self {
            Value::I32(n) => *n,
            Value::Bool(b) => i32::from(*b),
            Value::Unit => 0,
            _ => panic!("expected i32, got {self:?}"),
        }
    }

    pub fn as_clock(&self) -> u64 {
        match self {
            Value::Clock(mask) => *mask,
            Value::I32(n) => *n as u64,
            _ => panic!("expected clock bitmask, got {self:?}"),
        }
    }

    pub fn clock(&self) -> Option<u64> {
        match self {
            Value::Thunk { clock, .. } => Some(*clock),
            Value::Wait { channel_idx } => Some(1u64 << channel_idx),
            _ => None,
        }
    }

    pub fn is_later(&self) -> bool {
        matches!(self, Value::Thunk { .. } | Value::Wait { .. })
    }

    pub fn is_sig(&self) -> bool {
        matches!(self, Value::Tuple(box [_, tail]) if tail.is_later())
    }

    /// Advance a signal by either pulling out result or passing value directly
    pub fn advance_sig(self, thunk: &mut Value) -> Value {
        if self.is_sig() {
            let Value::Tuple(elems) = self else {
                unreachable!()
            };
            let mut elems = elems.into_vec();
            let next = elems.remove(1);
            *thunk = next;
            elems.remove(0)
        } else {
            self
        }
    }

    fn as_bool(&self) -> bool {
        match self {
            Value::Bool(b) => *b,
            Value::I32(n) => *n != 0,
            Value::Clock(mask) => *mask != 0,
            _ => panic!("expected bool, got {self:?}"),
        }
    }
}

pub struct VM<W: WasmBackend> {
    pub bytecode_fns: Vec<Function>,
    stack: Vec<Value>,
    wasm_backend: W,
    pub channels: Vec<Option<i32>>,
    current_tick: Option<u64>,
}

fn bin_i32(stack: &mut Vec<Value>, f: impl FnOnce(i32, i32) -> Value) {
    let r = stack.pop().unwrap().as_i32();
    let l = stack.pop().unwrap().as_i32();
    stack.push(f(l, r));
}

impl<W: WasmBackend> VM<W> {
    pub fn new(bytecode_fns: Vec<Function>, wasm_backend: W) -> Self {
        VM {
            bytecode_fns,
            stack: Vec::with_capacity(64),
            wasm_backend,
            channels: vec![],
            current_tick: None,
        }
    }

    pub fn current_tick(&self) -> Option<u64> {
        self.current_tick
    }

    pub fn init_channels(&mut self, count: usize) {
        assert!(count <= 64, "ComRaTT supports at most 64 channels");
        self.channels = vec![None; count];
    }

    /// Unpack an initial output value according to Async RaTT `init` semantics
    pub fn unpack_initial_output(init_val: Value) -> (Option<Value>, Value) {
        if init_val.is_sig() {
            let mut tail_slot = Value::Unit;
            let head = init_val.advance_sig(&mut tail_slot);
            (Some(head), tail_slot)
        } else {
            (None, init_val)
        }
    }

    pub fn call_wasm(&mut self, idx: u32, args: &[i32]) -> i32 {
        self.wasm_backend.call(idx, args)
    }

    /// Step the VM one tick on a single channel.
    pub fn step(
        &mut self,
        output_thunks: &mut [Value],
        channel_idx: usize,
        val: i32,
    ) -> Vec<(u32, Value)> {
        self.step_multi(output_thunks, &[(channel_idx, val)])
    }

    /// Step the VM one tick with one or more simultaneous channel events.
    pub fn step_multi(
        &mut self,
        output_thunks: &mut [Value],
        events: &[(usize, i32)],
    ) -> Vec<(u32, Value)> {
        let mut mask: u64 = 0;
        for &(ch, val) in events {
            assert!(ch < 64, "channel index >= 64");
            assert!(
                ch < self.channels.len(),
                "channel index {ch} out of range ({})",
                self.channels.len()
            );
            self.channels[ch] = Some(val);
            mask |= 1u64 << ch;
        }

        let mut updates = Vec::with_capacity(output_thunks.len());
        for (i, thunk) in output_thunks.iter_mut().enumerate() {
            let Some(clock) = thunk.clock() else {
                continue;
            };
            if clock & mask == 0 {
                continue;
            }

            self.current_tick = Some(mask);

            let stepped = match std::mem::replace(thunk, Value::Unit) {
                Value::Thunk {
                    fun_idx, captures, ..
                } => self.execute(fun_idx, captures.into_vec()),
                Value::Wait { channel_idx } => Value::I32(
                    self.channels[channel_idx as usize].expect("forced inactive channel"),
                ),
                other => panic!("expected thunk at output {i}, got {other:?}"),
            };

            updates.push((i as u32, stepped.advance_sig(thunk)));
            self.current_tick = None;
        }

        for &(ch, _) in events {
            self.channels[ch] = None;
        }
        updates
    }

    pub fn force_all(&mut self, mut val: Value) -> Value {
        loop {
            match val {
                Value::Thunk {
                    fun_idx, captures, ..
                } => {
                    val = self.execute(fun_idx, captures.into_vec());
                }
                Value::Wait { channel_idx } => {
                    val = Value::I32(
                        self.channels[channel_idx as usize].expect("forced inactive channel"),
                    )
                }
                _ => return val,
            }
        }
    }

    pub fn execute(&mut self, fn_idx: u32, args: Vec<Value>) -> Value {
        let local_count = self.bytecode_fns[fn_idx as usize].local_count as usize;
        let mut locals = args;
        locals.resize(local_count, Value::Unit);
        let mut instruction_ptr: usize = 0;

        loop {
            let op = self.bytecode_fns[fn_idx as usize].ops[instruction_ptr];
            instruction_ptr += 1;

            match op {
                Op::ConstI32(n) => self.stack.push(Value::I32(n)),
                Op::ConstBool(b) => self.stack.push(Value::Bool(b)),
                Op::ConstUnit => self.stack.push(Value::Unit),

                Op::Add => bin_i32(&mut self.stack, |a, b| Value::I32(a.wrapping_add(b))),
                Op::Sub => bin_i32(&mut self.stack, |a, b| Value::I32(a.wrapping_sub(b))),
                Op::Mul => bin_i32(&mut self.stack, |a, b| Value::I32(a.wrapping_mul(b))),
                Op::Div => bin_i32(&mut self.stack, |a, b| {
                    assert!(b != 0, "division by zero");
                    Value::I32(a.wrapping_div(b))
                }),
                Op::Eq => bin_i32(&mut self.stack, |a, b| Value::Bool(a == b)),
                Op::Neq => bin_i32(&mut self.stack, |a, b| Value::Bool(a != b)),
                Op::Lt => bin_i32(&mut self.stack, |a, b| Value::Bool(a < b)),
                Op::Lte => bin_i32(&mut self.stack, |a, b| Value::Bool(a <= b)),
                Op::Gt => bin_i32(&mut self.stack, |a, b| Value::Bool(a > b)),
                Op::Gte => bin_i32(&mut self.stack, |a, b| Value::Bool(a >= b)),

                Op::Load(idx) => self.stack.push(locals[idx as usize].clone()),

                Op::Store(idx) => {
                    let val = self.stack.pop().unwrap();
                    let idx = idx as usize;
                    if idx >= locals.len() {
                        locals.resize(idx + 1, Value::Unit);
                    }
                    locals[idx] = val;
                }

                Op::JumpIfFalse(target) => {
                    if !self.stack.pop().unwrap().as_bool() {
                        instruction_ptr = target as usize;
                    }
                }
                Op::Jump(target) => {
                    instruction_ptr = target as usize;
                }

                Op::GetClock => {
                    let val = self.stack.pop().unwrap();
                    self.stack.push(Value::Clock(val.clock().unwrap_or(0)));
                }

                Op::ConstClock(mask) => self.stack.push(Value::Clock(mask)),

                Op::BitOr => {
                    let r = self.stack.pop().unwrap().as_clock();
                    let l = self.stack.pop().unwrap().as_clock();
                    self.stack.push(Value::Clock(l | r))
                }

                Op::MakeTuple(count) => {
                    let start = self.stack.len() - count as usize;
                    let elems: Box<[Value]> = self.stack.drain(start..).collect();
                    self.stack.push(Value::Tuple(elems));
                }

                Op::AccessTuple(idx) => match self.stack.pop().unwrap() {
                    Value::Tuple(elems) => self.stack.push(elems[idx as usize].clone()),
                    other => panic!("AccessTuple on non-tuple: {other:?}"),
                },

                Op::CallWasm(idx, argc) => {
                    let start = self.stack.len() - argc as usize;
                    let args: Vec<i32> = self.stack.drain(start..).map(|v| v.as_i32()).collect();
                    let result = self.call_wasm(idx, &args);
                    self.stack.push(Value::I32(result));
                }

                Op::CallBytecode(idx, argc) => {
                    let start = self.stack.len() - argc as usize;
                    let args: Vec<Value> = self.stack.drain(start..).collect();
                    let result = self.execute(idx, args);
                    self.stack.push(result);
                }

                Op::Return => {
                    return self.stack.pop().unwrap_or(Value::Unit);
                }

                Op::Thunk(thunk_fun, capture_count) => {
                    let clock = self.stack.pop().unwrap().as_clock();
                    let start = self.stack.len() - capture_count as usize;
                    let captures: Box<[Value]> = self.stack.drain(start..).collect();
                    self.stack.push(Value::Thunk {
                        fun_idx: thunk_fun,
                        captures,
                        clock,
                    });
                }

                Op::Wait(channel_idx) => {
                    self.stack.push(Value::Wait { channel_idx });
                }

                Op::Force => match self.stack.pop().unwrap() {
                    Value::Thunk {
                        fun_idx: thunk_idx,
                        captures,
                        clock,
                    } => {
                        let tick = self.current_tick.expect("forced thunk outside active tick");
                        assert!(
                            tick & clock != 0,
                            "forced thunk (clock 0x{clock:x}) on non-matching tick 0x{tick:x}"
                        );
                        let result = self.execute(thunk_idx, captures.into_vec());
                        self.stack.push(result);
                    }
                    Value::Wait { channel_idx } => {
                        let val = self.channels[channel_idx as usize]
                            .expect("causality violation: forced inactive channel");
                        self.stack.push(Value::I32(val));
                    }
                    other => panic!("Tried to force on non-thunk: {other:?}"),
                },
                Op::PushTick => {
                    let Some(active_channel) = self.current_tick else {
                        unreachable!("This should not be called when no channel is active");
                    };
                    self.stack.push(Value::Clock(active_channel));
                }
                Op::BitAnd => {
                    let r = self.stack.pop().unwrap().as_clock();
                    let l = self.stack.pop().unwrap().as_clock();
                    self.stack.push(Value::Clock(l & r));
                }
            }
        }
    }
}
