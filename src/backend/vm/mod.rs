mod builtins;
mod error;
mod frame;
#[cfg(test)]
mod tests;
pub mod values;
use rayon::{iter::ParallelIterator, str::ParallelString};
use slab::Slab;
use std::{
	collections::HashMap,
	mem,
	ops::{Deref, Index},
};
use values::*;

use crate::{
	backend::{
		instructions::*,
		vm::{
			builtins::get_builtins,
			error::{ErrCode, Type, VmErr},
			frame::{CallStack, Frame},
		},
	},
	symbols::SymbolArray,
};

macro_rules! impl_binary_op {
    ($self:ident, $op:tt) => {{
        let (lhs, rhs) = $self.pop_pair()?;
        $self.typecheck_pair(&lhs, &rhs)?;
        let result = match (lhs, rhs) {
            (Value::Int(left), Value::Int(right)) => Value::Int(left $op right),
            (Value::Float(left), Value::Float(right)) => Value::Float(left $op right),
            (val, _) => return Err(ErrCode::UnsupportedOperation {
                op: stringify!($op).to_string(),
                target: val.into(),
            }.into_vmerr($self.ip)),
        };
        $self.push(result);
        $self.inc_ip();
        Ok(())
    }};
}

/// Implements a comparison operation for Ints and Floats.
macro_rules! impl_comparison_op {
    ($self:ident, $op:tt) => {{
        let (lhs, rhs) = $self.pop_pair()?;
        $self.typecheck_pair(&lhs, &rhs)?;
        let result = match (lhs, rhs) {
            (Value::Int(left), Value::Int(right)) => Value::Bool(left $op right),
            (Value::Float(left), Value::Float(right)) => Value::Bool(left $op right),
            (val, _) => return Err(ErrCode::UnsupportedOperation {
                op: stringify!($op).to_string(),
                target: val.into(),
            }.into_vmerr($self.ip)),
        };
        $self.push(result);
        $self.inc_ip();
        Ok(())
    }};
}

/// Implements a logical operation for Bools.
macro_rules! impl_logical_op {
    ($self:ident, $op:tt) => {{
        let (lhs, rhs) = $self.pop_pair()?;
        let (Value::Bool(left), Value::Bool(right)) = (lhs.clone(), rhs.clone()) else {
             return Err(ErrCode::InvalidType {
                expected: Type::Bool,
                got: if !matches!(lhs, Value::Bool(_)) { lhs.into() } else { rhs.into() },
            }.into_vmerr($self.ip));
        };
        $self.push(Value::Bool(left $op right));
        $self.inc_ip();
        Ok(())
    }};
}
#[derive(Debug, Clone)]
struct IndexOrigin<T = Value> {
	pub value: T,
	pub origin: usize,
}
impl<T> From<(T, usize)> for IndexOrigin<T> {
	fn from(value: (T, usize)) -> Self {
		Self {
			value: value.0,
			origin: value.1,
		}
	}
}
#[derive(Debug)]
pub struct ManagedObject {
	pub obj: Object,
	pub refcount: usize,
}
impl From<Object> for ManagedObject {
	fn from(value: Object) -> Self {
		Self {
			obj: value,
			refcount: 0,
		}
	}
}
#[derive(Debug, Default)]
pub struct ObjectHeap {
	items: Slab<ManagedObject>,
}
impl ObjectHeap {
	pub fn new() -> Self {
		Self::default()
	}
	pub fn add(&mut self, obj: Object) -> Value {
		let id = self.items.insert(obj.into());
		Value::ObjectRef(id)
	}
	pub fn inc_ref(&mut self, id: usize) -> Option<Value> {
		if !self.items.contains(id) {
			return None;
		}
		self.items[id].refcount += 1;
		Some(Value::ObjectRef(id))
	}
	pub fn dec_ref(&mut self, id: usize) -> Option<Value> {
		if !self.items.contains(id) {
			return None;
		}
		let obj = &mut self.items[id];
		if obj.refcount == 0 {
			self.items.remove(id);
			return None;
		}
		obj.refcount -= 1;
		Some(Value::ObjectRef(id))
	}
	pub fn get(&self, id: usize) -> Option<&Object> {
		self.items.get(id).map(|m_object| &m_object.obj)
	}
	pub fn get_mut(&mut self, id: usize) -> Option<&mut Object> {
		self.items.get_mut(id).map(|m_object| &mut m_object.obj)
	}
}
impl From<Box<[Object]>> for ObjectHeap {
	fn from(value: Box<[Object]>) -> Self {
		let objects = value
			.into_iter()
			.enumerate()
			.map(|(id, obj)| (id, ManagedObject { obj, refcount: 1 }));
		Self {
			items: Slab::from_iter(objects),
		}
	}
}
impl Index<usize> for ObjectHeap {
	type Output = Object;
	fn index(&self, index: usize) -> &Self::Output {
		&self.items[index].obj
	}
}

#[derive(Debug)]
pub struct StackVM<'a> {
	/// Instruction pointer
	ip: usize,
	proc: Box<[OpCode]>,
	op_args: Box<[u64]>,
	arg_cursor: usize,
	call_stack: CallStack,
	is_finished: bool,
	objects: ObjectHeap,
	const_pool: Box<[Value]>,
	_symbol_pool: SymbolArray<'a>,
	pub value_map: Vec<usize>,
	pub values: Vec<Value>,
	pub globals: Box<[Value]>,
}

pub type Result<T = ()> = std::result::Result<T, VmErr>;
impl<'a> StackVM<'a> {
	pub fn new(bytecode: ByteCode<'a>) -> Self {
		// this is done so the builtins dont colide with the user defined globals
		let mut new_globals = get_builtins();
		new_globals.extend_from_slice(&bytecode.globals);
		new_globals.resize(bytecode.global_count.into(), Value::Undefined);
		let mut vm = Self {
			ip: 0,
			arg_cursor: 0,
			objects: ObjectHeap::from(bytecode.object_pool),
			is_finished: false,
			call_stack: CallStack::new(),
			values: vec![],
			value_map: vec![],
			proc: bytecode.ops,
			op_args: bytecode.op_args,
			globals: new_globals.into_boxed_slice(),
			const_pool: bytecode.const_pool,
			_symbol_pool: bytecode.symbol_pool,
		};

		let frame = Frame::new_toplevel(bytecode.local_count);
		vm.call_stack = CallStack::new();
		vm.push_frame(frame)
			.expect("If this ever occurs something went wrong");
		vm
	}

	pub fn exec(&mut self) -> Result {
		while let Some(op) = self.proc.get(self.ip) {
			if self.is_finished {
				break;
			}
			self.exec_op(*op)?;
		}

		Ok(())
	}
	fn stop(&mut self) {
		self.is_finished = true;
	}
	fn inc_ip(&mut self) {
		self.ip += 1
	}

	fn expect_frame(&mut self) -> Result<&mut Frame> {
		let Some(frame) = self.call_stack.peek_mut() else {
			return Err(ErrCode::ExpectedStackFrame.into_vmerr(self.ip));
		};
		Ok(frame)
	}
	fn load_local(&mut self, id: usize) -> Result {
		let index = self.ip;
		let val = self
			.expect_frame()?
			.get(id)
			.ok_or(ErrCode::InvalidStackIndex(id).into_vmerr(index))?;
		match val {
			Value::Undefined => return Err(ErrCode::UsedBeforeInit.into_vmerr(index)),
			Value::ObjectRef(id) => {
				let id = *id;
				let Some(obj) = self.objects.get(id) else {
					return Err(
						ErrCode::Unspecified("Invalid object id".to_string()).into_vmerr(index)
					);
				};
				if let Object::String(string) = obj {
					let id = self.add_object(Object::String(string.clone()));
					self.push(id);
				} else {
					let obj = self.objects.inc_ref(id).unwrap();
					self.push(obj);
				}
			}
			value => {
				let value = value.clone();
				self.push(value);
			}
		}

		self.inc_ip();
		Ok(())
	}
	fn store_local(&mut self, id: usize) -> Result {
		let val = self.pop()?;
		// Ensure the index exists before storing
		let frame = self.expect_frame()?;
		frame[id] = val;
		self.inc_ip();
		Ok(())
	}
	fn peek(&self) -> Option<&Value> {
		self.values.last()
	}
	fn type_error<T>(&self, expected: Type, got: IndexOrigin) -> Result<T> {
		let origin = got.origin;
		Err(ErrCode::InvalidType {
			expected,
			got: got.value.into(),
		}
		.into_vmerr(origin))
	}

	fn add_object(&mut self, obj: impl Into<Object>) -> Value {
		self.objects.add(obj.into())
	}
	pub(crate) fn get_object(&self, id: usize) -> Option<&Object> {
		self.objects.get(id)
	}
	pub(crate) fn expect_object(&self, id: usize, origin: usize) -> Result<&Object> {
		self.objects
			.get(id)
			.ok_or(ErrCode::InvalidObjectRef(id).into_vmerr(origin))
	}
	fn push_object(&mut self, obj: impl Into<Object>) {
		let objref = self.objects.add(obj.into());
		self.values.push(objref);
		self.value_map.push(self.ip);
	}

	fn get_index(&mut self) -> Result<usize> {
		let oparg = std::mem::take(&mut self.op_args[self.arg_cursor]);
		self.arg_cursor += 1;
		#[cfg(target_pointer_width = "32")]
		if oparg > usize::MAX as u64 {
			std::hint::cold_path::cold_path();
			return Err(ErrCode::IndexOutOfBounds.into_vmerr(self.ip));
		}
		Ok(oparg as usize)
	}
	fn get_args(&mut self) -> u64 {
		let oparg = std::mem::take(&mut self.op_args[self.arg_cursor]);
		self.arg_cursor += 1;
		oparg
	}
}
impl<'a> StackVM<'a> {
	fn exec_op(&mut self, op: OpCode) -> Result<()> {
		match op {
			OpCode::NoOp => {
				self.inc_ip();
				Ok(())
			}
			OpCode::LoadConst => {
				let args = self.get_index()?;
				self.push_const(args);
				self.inc_ip();
				Ok(())
			}
			OpCode::Pop => {
				let val = self.pop()?;
				if let Value::ObjectRef(id) = val {
					self.objects.dec_ref(id);
				}
				self.inc_ip();
				Ok(())
			}
			OpCode::Goto => {
				let position = self.get_index()?;
				self.ip = position;
				Ok(())
			}
			OpCode::Exit => {
				self.stop();
				Ok(())
			}
			OpCode::Flush => {
				self.values.clear();
				self.value_map.clear();
				self.inc_ip();
				Ok(())
			}
			OpCode::FlushNull => {
				self.values.clear();
				self.value_map.clear();
				self.push(Value::Null);
				self.inc_ip();
				Ok(())
			}

			// Extracted larger branches
			OpCode::Branch => self.exec_branch(false),
			OpCode::NotBranch => self.exec_branch(true),
			OpCode::StoreGlobal => self.exec_store_global(),
			OpCode::SwapWith => self.exec_swap_with(),
			OpCode::SetNull => self.exec_set_null(),

			// Already extracted or naturally complex
			OpCode::Add => self.exec_add(),
			OpCode::Sub => self.exec_sub(),
			OpCode::Mult => self.exec_mult(),
			OpCode::Div => self.exec_div(),
			OpCode::Mod => self.exec_mod(),
			OpCode::Greater => self.exec_greater(),
			OpCode::Lesser => self.exec_lesser(),
			OpCode::GreaterEq => self.exec_greater_eq(),
			OpCode::LesserEq => self.exec_lesser_eq(),
			OpCode::And => self.exec_and(),
			OpCode::Or => self.exec_or(),
			OpCode::Eq => self.exec_eq(),
			OpCode::NotEq => self.exec_not_eq(),
			OpCode::Neg => self.exec_neg(),
			OpCode::Not => self.exec_not(),
			OpCode::NullCo => self.exec_null_co(),
			OpCode::Call => self.exec_call(0),
			OpCode::Call1 => self.exec_call(1),
			OpCode::Call2 => self.exec_call(2),
			OpCode::Call3 => self.exec_call(3),
			OpCode::Call4 => self.exec_call(4),

			OpCode::CallN => {
				let args = self.get_args() as u8;
				self.exec_call(args)
			}
			OpCode::LoadGlobal => self.exec_loadglobal(),
			OpCode::LoadLocal => {
				let args = self.get_index()?;
				self.load_local(args)
			}
			OpCode::StoreLocal => {
				let args = self.get_index()?;
				self.store_local(args)
			}
			OpCode::Ret => self.exec_ret(),
			OpCode::Index => {
				self.exec_index()?;
				self.inc_ip();
				Ok(())
			}
			OpCode::IndexMut => {
				self.exec_index_mut()?;
				self.inc_ip();
				Ok(())
			}
			OpCode::MakeList => {
				let len = self.get_index()?;
				let chunk = self.pop_chunk(len);
				self.push_object(ListObject(chunk));
				self.inc_ip();
				Ok(())
			}
			OpCode::NewInstance => self.exec_new_instance(),
			_ => todo!(),
		}
	}

	fn exec_branch(&mut self, jump_if_true: bool) -> Result {
		let position = self.get_index()?;
		let cond = self.pop_raw()?;
		let Value::Bool(b) = cond.value else {
			return self.type_error(Type::Bool, cond);
		};
		if b == jump_if_true {
			self.ip = position;
		} else {
			self.inc_ip();
		}
		Ok(())
	}

	fn exec_store_global(&mut self) -> Result {
		let index = self.get_index()?;
		let val = self.pop()?;
		let slot = self
			.globals
			.get_mut(index)
			.ok_or_else(|| ErrCode::InvalidStackIndex(index).into_vmerr(self.ip))?;
		*slot = val;
		self.inc_ip();
		Ok(())
	}

	fn exec_swap_with(&mut self) -> Result {
		let index = self.get_index()?;
		let value = self.load_const(index);
		if let Some(cur) = self.values.last_mut() {
			*cur = value;
		} else {
			self.push(value);
		}
		self.inc_ip();
		Ok(())
	}

	fn exec_set_null(&mut self) -> Result {
		if let Some(cur) = self.values.last_mut() {
			*cur = Value::Null;
		} else {
			self.push(Value::Null);
		}
		self.inc_ip();
		Ok(())
	}

	fn exec_loadglobal(&mut self) -> Result {
		let index = self.get_index()?;
		// Using .get() for safe access in case of invalid index from codegen
		let val = self
			.globals
			.get(index)
			.cloned()
			.ok_or(ErrCode::InvalidStackIndex(index).into_vmerr(self.ip))?;

		if matches!(val, Value::Undefined) {
			return Err(ErrCode::UsedBeforeInit.into_vmerr(self.ip));
		}
		self.push(val);
		self.inc_ip();
		Ok(())
	}
	fn pop(&mut self) -> Result<Value> {
		self.value_map.pop();
		self.values
			.pop()
			.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))
	}
	fn pop_raw(&mut self) -> Result<IndexOrigin> {
		//dbg!(&self.values);
		Ok((
			self.values
				.pop()
				.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))?,
			self.value_map
				.pop()
				.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))?,
		)
			.into())
	}

	fn load_const(&mut self, id: usize) -> Value {
		mem::replace(&mut self.const_pool[id], Value::Undefined)
	}
	fn push_const(&mut self, id: usize) {
		let value = self.load_const(id);
		if let Value::ObjectRef(id) = &value {
			let id = *id;
			self.objects.inc_ref(id);
		}
		self.values.push(value);
		self.value_map.push(self.ip);
	}
	fn push(&mut self, value: Value) {
		if let Value::ObjectRef(id) = &value {
			let id = *id;
			self.objects.inc_ref(id);
		}
		self.values.push(value);
		self.value_map.push(self.ip);
	}
	fn pop_chunk(&mut self, len: usize) -> Vec<Value> {
		self.values.drain(self.values.len() - len..).collect()
	}
	fn pop_chunk_raw(&mut self, len: usize) -> Vec<IndexOrigin> {
		self.values
			.drain(self.values.len() - len..)
			.zip(self.value_map.drain(self.value_map.len() - len..))
			.map(IndexOrigin::from)
			.collect()
	}
	fn pop_pair(&mut self) -> Result<(Value, Value)> {
		let right = self.pop()?;
		let left = self.pop()?;
		Ok((left, right))
	}
	fn pop_pair_raw(&mut self) -> Result<(IndexOrigin, IndexOrigin)> {
		let right = self.pop_raw()?;
		let left = self.pop_raw()?;

		Ok((left, right))
	}
}
//Arithmetic ops impl
impl<'a> StackVM<'a> {
	fn typecheck_pair(&mut self, left: &Value, right: &Value) -> Result {
		if mem::discriminant(left) != mem::discriminant(right) {
			return Err(ErrCode::MixedTypes {
				first: left.clone().into(),
				last: right.clone().into(),
			}
			.into_vmerr(self.ip));
		}

		Ok(())
	}

	fn exec_add_native_obj(&self, left: &dyn NativeTrait, right: Value) -> Result<WholeValue> {
		left.lang_add(right, self)
			.map_err(|err| VmErr::new(self.ip, err))
	}
	fn exec_add_object(&mut self, left: IndexOrigin<usize>, right: IndexOrigin) -> Result {
		let obj = self.expect_object(left.value, left.origin)?;
		let value = match obj {
			Object::Native(obj) => self
				.exec_add_native_obj(obj.deref(), right.value)?
				.to_value(self),
			Object::String(obj) => self.exec_add_native_obj(obj, right.value)?.to_value(self),
			Object::List(_) => {
				return Err(ErrCode::UnsupportedOperation {
					op: "+".to_string(),
					target: Type::Class,
				}
				.into_vmerr(self.ip));
			}
			Object::Class(_) => {
				return Err(ErrCode::UnsupportedOperation {
					op: "+".to_string(),
					target: Type::Class,
				}
				.into_vmerr(self.ip));
			}

			Object::Instance(inst) => {
				todo!()
			}
		};
		self.push(value);
		Ok(())
	}
	fn exec_add(&mut self) -> Result {
		let (lhs, rhs) = self.pop_pair_raw()?;
		self.typecheck_pair(&lhs.value, &rhs.value)?;
		let lhs_origin = lhs.origin;
		let lhs = lhs.value;
		let rhs_origin = rhs.origin;
		let rhs = rhs.value;
		match (lhs, rhs) {
			(Value::Int(left), Value::Int(right)) => self.push(Value::Int(left + right)),
			(Value::Float(left), Value::Float(right)) => self.push(Value::Float(left + right)),
			(Value::ObjectRef(id), value) => {
				self.exec_add_object((id, lhs_origin).into(), (value, rhs_origin).into())?
			}
			(val, _) => {
				return Err(ErrCode::UnsupportedOperation {
					op: "+".to_string(),
					target: val.into(),
				}
				.into_vmerr(self.ip));
			}
		}
		self.inc_ip();
		Ok(())
	}

	fn exec_sub(&mut self) -> Result {
		impl_binary_op!(self, -)
	}
	fn exec_mult(&mut self) -> Result {
		impl_binary_op!(self, *)
	}
	fn exec_div(&mut self) -> Result {
		impl_binary_op!(self, /)
	}
	fn exec_mod(&mut self) -> Result {
		impl_binary_op!(self, %)
	}

	fn exec_greater(&mut self) -> Result {
		impl_comparison_op!(self, >)
	}
	fn exec_lesser(&mut self) -> Result {
		impl_comparison_op!(self, <)
	}
	fn exec_greater_eq(&mut self) -> Result {
		impl_comparison_op!(self, >=)
	}
	fn exec_lesser_eq(&mut self) -> Result {
		impl_comparison_op!(self, <=)
	}

	fn exec_and(&mut self) -> Result {
		impl_logical_op!(self, &&)
	}
	fn exec_or(&mut self) -> Result {
		impl_logical_op!(self, ||)
	}

	fn exec_eq(&mut self) -> Result {
		let (lhs, rhs) = self.pop_pair_raw()?;
		let result = match (lhs.value, rhs.value) {
			(Value::ObjectRef(id), right) => self.exec_object_eq(id, right, lhs.origin)?,
			(Value::Int(left), Value::Int(right)) => left == right,
			(Value::Float(left), Value::Float(right)) => left == right,
			(Value::Bool(left), Value::Bool(right)) => left == right,
			(Value::Null, Value::Null) | (Value::Undefined, Value::Undefined) => true,
			_ => false,
		};
		self.push(Value::Bool(result));
		self.inc_ip();
		Ok(())
	}

	fn exec_object_eq(&self, id: usize, right: Value, origin: usize) -> Result<bool> {
		let object = self.expect_object(id, origin)?;
		let result = match object {
			Object::Native(native) => native.lang_eq(right, self),
			Object::String(string) => string.lang_eq(right, self),
			object => {
				return Ok(
					matches!(right, Value::ObjectRef(other_id) if other_id == id)
						&& matches!(
							object,
							Object::List(_) | Object::Class(_) | Object::Instance(_)
						),
				);
			}
		}
		.map_err(|err| VmErr::new(self.ip, err))?;
		let result = match result {
			WholeValue::Value(value) => value,
			WholeValue::Object(object) => {
				return Err(ErrCode::InvalidType {
					expected: Type::Bool,
					got: object.into(),
				}
				.into_vmerr(self.ip));
			}
		};
		let Value::Bool(result) = result else {
			return Err(ErrCode::InvalidType {
				expected: Type::Bool,
				got: result.into(),
			}
			.into_vmerr(self.ip));
		};
		Ok(result)
	}

	fn exec_not_eq(&mut self) -> Result {
		self.exec_eq()?;
		let val = self.pop()?;
		if let Value::Bool(b) = val {
			self.push(Value::Bool(!b));
		}

		Ok(())
	}

	fn exec_neg(&mut self) -> Result {
		let val = self.pop()?;
		let result = match val {
			Value::Int(i) => Value::Int(-i),
			Value::Float(f) => Value::Float(-f),
			_ => {
				return Err(ErrCode::UnsupportedOperation {
					op: "-()".to_string(),
					target: val.into(),
				}
				.into_vmerr(self.ip));
			}
		};
		self.push(result);
		self.inc_ip();
		Ok(())
	}

	fn exec_not(&mut self) -> Result {
		let val = self.pop()?;
		let Value::Bool(b) = val else {
			return Err(ErrCode::InvalidType {
				expected: Type::Bool,
				got: val.into(),
			}
			.into_vmerr(self.ip));
		};
		self.push(Value::Bool(!b));
		self.inc_ip();
		Ok(())
	}

	fn exec_null_co(&mut self) -> Result {
		let (lhs, rhs) = self.pop_pair()?;
		if matches!(lhs, Value::Null) {
			self.push(rhs);
		} else {
			self.push(lhs);
		}
		self.inc_ip();
		Ok(())
	}
}
// Functions impl
impl<'a> StackVM<'a> {
	fn exec_native_call(&mut self, func: NativeFunction, arg_len: u8) -> Result {
		if !func.is_arglen_valid(arg_len) {
			return Err(ErrCode::InvalidFuncArgs {
				expected: arg_len,
				got: func.get_param_count(),
			}
			.into_vmerr(self.ip));
		}
		let args = self.pop_chunk(arg_len.into());

		match func.call(self, &args) {
			Ok(res) => {
				self.push(res);
				self.inc_ip();
				Ok(())
			}
			Err(err) => match err {
				CallError::Major(err) => Err(err.into_vmerr(self.ip)),
				CallError::Unspecified(err) => Err(VmErr::other(self.ip, err)),
			},
		}
	}
	fn exec_func_call(&mut self, address: usize, func_data: FuncData, arg_len: u8) -> Result {
		let param_count = func_data.get_param_count();

		if arg_len != param_count {
			return Err(ErrCode::InvalidFuncArgs {
				expected: arg_len,
				got: param_count,
			}
			.into_vmerr(self.ip));
		}
		let args = if param_count == 0 {
			vec![]
		} else {
			self.pop_chunk(arg_len as usize)
		};

		let mut frame = Frame::new(address, func_data, self.ip);
		frame.set_values(&args);
		let func_address = frame.address;
		self.push_frame(frame)?;
		self.ip = func_address;
		Ok(())
	}
	fn exec_ret(&mut self) -> Result {
		let value = self.pop()?;
		let Some(frame) = self.call_stack.pop() else {
			self.stop();
			return Ok(());
		};
		self.push(value);
		self.ip = frame.ret_address + 1;
		Ok(())
	}
	fn exec_call(&mut self, arg_len: u8) -> Result {
		let value = self.pop()?;

		match value {
			Value::NativeFunction(func) => self.exec_native_call(func, arg_len)?,
			Value::Function { address, data } => self.exec_func_call(address, data, arg_len)?,
			_ => {
				return Err(ErrCode::InvalidType {
					expected: Type::Function,
					got: value.into(),
				}
				.into_vmerr(self.ip));
			}
		};

		Ok(())
	}
	fn push_frame(&mut self, frame: Frame) -> Result {
		if self.call_stack.push(frame).is_err() {
			return Err(ErrCode::StackOverflow.into_vmerr(self.ip));
		};
		Ok(())
	}
}
impl<'a> StackVM<'a> {
	fn exec_index(&mut self) -> Result {
		let refid = self.pop_raw()?;
		let index = self.pop_raw()?;

		let Value::ObjectRef(refid) = refid.value else {
			return self.type_error(Type::ObjectRef, refid);
		};
		let result = {
			let Some(obj) = self.objects.get(refid) else {
				return Err(ErrCode::InvalidObjectRef(refid).into_vmerr(self.ip));
			};
			match obj {
				Object::String(string) => string.lang_index(index.value, self),
				Object::Native(native) => native.lang_index(index.value, self),
				_ => todo!(),
			}
			.map_err(|err| VmErr::new(index.origin, err))?
		};
		let value = result.to_value(self);
		self.push(value);
		Ok(())
	}

	fn exec_index_mut(&mut self) -> Result {
		let target = self.pop_raw()?;
		let index = self.pop()?;
		let value = self.pop()?;
		let Value::ObjectRef(id) = target.value else {
			return self.type_error(Type::ObjectRef, target);
		};
		let result = match value {
			Value::ObjectRef(value_id) if value_id != id => {
				if !self.objects.items.contains(id) {
					return Err(ErrCode::InvalidObjectRef(id).into_vmerr(self.ip));
				}
				if !self.objects.items.contains(value_id) {
					return Err(ErrCode::InvalidObjectRef(value_id).into_vmerr(self.ip));
				}
				let [target, value] = self
					.objects
					.items
					.get_disjoint_mut([id, value_id])
					.map_err(|_| ErrCode::InvalidObjectRef(value_id).into_vmerr(self.ip))?;
				call_lang_index_mut(
					&mut target.obj,
					index,
					NativeValue::Object(value_id, &value.obj),
				)
			}
			value => {
				let Some(target) = self.objects.get_mut(id) else {
					return Err(ErrCode::InvalidObjectRef(id).into_vmerr(self.ip));
				};
				call_lang_index_mut(target, index, NativeValue::Value(value))
			}
		};
		let _result = result.map_err(|err| VmErr::new(self.ip, err))?;
		Ok(())
	}
}

fn call_lang_index_mut(
	object: &mut Object,
	index: Value,
	value: NativeValue<'_>,
) -> NativeFuncResult<Option<WholeValue>> {
	match object {
		Object::Native(native) => native.lang_index_mut(index, value),
		Object::List(list) => list.lang_index_mut(index, value),
		Object::String(string) => string.lang_index_mut(index, value),
		object => ErrCode::UnsupportedOperation {
			op: "x[y] = z".to_string(),
			target: (&*object).into(),
		}
		.into(),
	}
}

impl<'a> StackVM<'a> {
	fn exec_new_instance(&mut self) -> Result {
		//step 1 get class
		let target = self.pop_raw()?;
		let Value::ObjectRef(ref_id) = target.value else {
			return self.type_error(Type::ObjectRef, target);
		};
		let obj = &self.objects[ref_id];
		let Object::Class(class) = obj else {
			return Err(ErrCode::InvalidType {
				expected: Type::Class,
				got: obj.into(),
			}
			.into_vmerr(target.origin));
		};
		let ctor_adress = class.ctor_adress;
		//step 2 make instance
		let instance = Instance {
			name: class.name,
			fields: class.instance_fields.clone(),
		};
		let refid = self.objects.add(instance.into());

		//step 3 call ctor
		let mut ctor_frame = Frame::new(ctor_adress, FuncData::new(1, 1), self.ip);
		ctor_frame.set(0, refid);
		self.push_frame(ctor_frame)?;
		self.ip = ctor_adress;
		self.load_local(0)?;
		Ok(())
	}
}
impl<'a> ByteCode<'a> {
	pub fn new_vm(self) -> StackVM<'a> {
		StackVM::new(self)
	}
}
impl<'a> From<ByteCode<'a>> for StackVM<'a> {
	fn from(value: ByteCode<'a>) -> Self {
		value.new_vm()
	}
}
