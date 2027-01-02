mod builtins;
mod error;
mod frame;
mod object_heap;
#[cfg(test)]
mod tests;
pub mod values;
use crate::{
	backend::{
		bytes::ByteRepr,
		instructions::*,
		vm::{
			builtins::get_builtins,
			error::{ErrCode, Type, VmErr},
			frame::{CallStack, Frame},
		},
	},
	collections::NonMaxU32,
	size_of,
	symbols::{FieldKey, SymbolArray, SymbolId},
};
use object_heap::*;
use std::{cmp::Ordering, collections::HashMap, mem, ops::Deref};
use values::*;
fn type_error<T, U: Into<Type>>(expected: Type, got: IndexOrigin<U>) -> Result<T> {
	let origin = got.origin;
	Err(ErrCode::InvalidType {
		expected,
		got: got.value.into(),
	}
	.into_vmerr(origin))
}

macro_rules! type_err {
	($expected: expr, $got: expr $(,)?) => {
		return type_error($expected, $got)
	};
	($expected: expr, $got: expr, $origin: expr $(,)?) => {
		return type_error($expected, ($got, $origin).into())
	};
}
fn unspec_err<T>(msg: &str, origin: usize) -> Result<T> {
	Err(ErrCode::Unspecified(msg.into()).into_vmerr(origin))
}
macro_rules! unspec_err {
	($msg: expr, $origin:expr) => {
		return unspec_err($msg, $origin)
	};
}
macro_rules! impl_binary_op {
    ($self:ident, $op:tt, $native_op:expr) => {{
        let (lhs, rhs) = $self.pop_pair_raw()?;
        $self.typecheck_pair(&lhs.value, &rhs.value)?;
        let result = match (lhs, rhs) {
            (IndexOrigin { value: Value::Int(left), .. }, IndexOrigin { value: Value::Int(right), .. }) => Value::Int(left $op right),
            (IndexOrigin { value: Value::Float(left), .. }, IndexOrigin { value: Value::Float(right), .. }) => Value::Float(left $op right),
            (IndexOrigin { value: Value::ObjectRef(id), origin }, right) => {
                $self.exec_binary_object((id, origin).into(), right, $native_op)?.to_value($self)
            },
            (IndexOrigin { value: val, .. }, _) => return Err(ErrCode::UnsupportedOperation {
                op: stringify!($op).to_string(),
                target: val.into(),
            }.into_vmerr($self.ip)),
        };
        $self.push(result);
        $self.inc_ip()?;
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
pub struct StackVM<'a> {
	/// Instruction pointer
	ip: usize,
	proc: Box<[u8]>,
	call_stack: CallStack,
	is_finished: bool,
	objects: ObjectHeap,
	const_pool: Box<[Value]>,
	symbol_pool: SymbolArray<'a>,
	pub value_map: Vec<usize>,
	pub values: Vec<Value>,
	pub globals: Box<[Value]>,
}

pub type Result<T = ()> = std::result::Result<T, VmErr>;

#[derive(Clone, Copy)]
enum BinaryOp {
	Sub,
	Mult,
	Div,
}

impl<'a> StackVM<'a> {
	pub fn new(bytecode: ByteCode<'a>) -> Self {
		// this is done so the builtins dont colide with the user defined globals
		let mut new_globals = get_builtins();
		new_globals.extend_from_slice(&bytecode.globals);
		new_globals.resize(bytecode.global_count, Value::Undefined);
		let mut vm = Self {
			ip: 0,
			objects: ObjectHeap::from(bytecode.object_pool),
			is_finished: false,
			call_stack: CallStack::new(),
			values: vec![],
			value_map: vec![],
			proc: bytecode.ops,
			globals: new_globals.into_boxed_slice(),
			const_pool: bytecode.const_pool,
			symbol_pool: bytecode.symbol_pool,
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
			let Some(op) = OpCode::from_repr(*op) else {
				return Err(ErrCode::InvalidOffset.into_vmerr(self.ip));
			};
			self.exec_op(op)?;
		}

		Ok(())
	}
	fn can_access_private(&self, type_id: NonMaxU32) -> Result<bool> {
		let frame = self.expect_frame()?;
		Ok(frame.parent_class.is_some_and(|parent| parent == type_id))
	}
	fn stop(&mut self) {
		self.is_finished = true;
	}
	fn inc_ip(&mut self) -> Result {
		let Some(op) = OpCode::from_repr(self.proc[self.ip]) else {
			return Err(ErrCode::InvalidOffset.into_vmerr(self.ip));
		};
		self.ip += op.instruction_size();
		Ok(())
	}
	fn expect_frame(&self) -> Result<&Frame> {
		self.call_stack.expect_frame(self.ip)
	}
	fn expect_frame_mut(&mut self) -> Result<&mut Frame> {
		self.call_stack.expect_frame_mut(self.ip)
	}
	fn load_local(&mut self, id: u16) -> Result {
		let index = self.ip;
		let val = self
			.expect_frame_mut()?
			.get(id)
			.ok_or(ErrCode::InvalidStackIndex(id as usize).into_vmerr(index))?;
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
				let value = *value;
				self.push(value);
			}
		}

		self.inc_ip()?;
		Ok(())
	}
	fn store_local(&mut self, id: u16) -> Result {
		let val = self.pop()?;
		// Ensure the index exists before storing
		let frame = self.expect_frame_mut()?;
		frame[id] = val;
		self.inc_ip()?;
		Ok(())
	}
	fn add_object(&mut self, obj: impl Into<Object>) -> Value {
		self.objects.add(obj.into())
	}
	pub(crate) fn get_object(&self, id: usize) -> Option<&Object> {
		self.objects.get(id)
	}
	fn object_from_value(&self, value: IndexOrigin) -> Result<IndexOrigin<&Object>> {
		let Value::ObjectRef(id) = value.value else {
			type_err!(Type::ObjectRef, value)
		};
		let Some(obj) = self.objects.get(id) else {
			return Err(ErrCode::InvalidObjectRef(id).into_vmerr(value.origin));
		};
		Ok((obj, value.origin).into())
	}
	pub(crate) fn expect_object(&self, id: usize, origin: usize) -> Result<&Object> {
		self.objects
			.get(id)
			.ok_or(ErrCode::InvalidObjectRef(id).into_vmerr(origin))
	}
	pub(crate) fn expect_object_mut(&mut self, id: usize, origin: usize) -> Result<&mut Object> {
		self.objects
			.get_mut(id)
			.ok_or(ErrCode::InvalidObjectRef(id).into_vmerr(origin))
	}
	fn expect_objects_mut<const N: usize>(
		&mut self,
		objects: [IndexOrigin<usize>; N],
	) -> Result<[&mut Object; N]> {
		for object in &objects {
			if !self.objects.has(object.value) {
				return Err(ErrCode::InvalidObjectRef(object.value).into_vmerr(object.origin));
			}
		}
		let error_origin = objects.last().map(|object| (object.value, object.origin));
		let objects = self
			.objects
			.items
			.get_disjoint_mut(objects.map(|object| object.value))
			.map_err(|_| {
				let (id, origin) = error_origin.expect("at least one object is required");
				ErrCode::InvalidObjectRef(id).into_vmerr(origin)
			})?;
		Ok(objects.map(|object| &mut object.obj))
	}
	fn push_object(&mut self, obj: impl Into<Object>) {
		let objref = self.objects.add(obj.into());
		self.values.push(objref);
		self.value_map.push(self.ip);
	}

	#[cfg(debug_assertions)]
	fn get_opcode(&self) -> OpCode {
		OpCode::from_repr(self.proc[self.ip]).unwrap()
	}
	fn get_index(&self) -> usize {
		#[cfg(debug_assertions)]
		if self.get_opcode().argument_size() != usize::BYTE_WIDTH {
			panic!(
				"Due to sheer stupidity the author used the wrong function to obtain the instructions arguments.\nInstruction: {}",
				self.get_opcode()
			)
		}
		usize::read_bytes_at(&self.proc, self.ip + 1).unwrap()
	}
	fn get_u32_arg(&self) -> u32 {
		#[cfg(debug_assertions)]
		if self.get_opcode().argument_size() != u32::BYTE_WIDTH {
			panic!(
				"Due to sheer stupidity the author used the wrong function to obtain the instructions arguments.\nInstruction: {}",
				self.get_opcode()
			)
		}
		u32::read_bytes_at(&self.proc, self.ip + 1).unwrap()
	}
	fn get_u16_arg(&self) -> u16 {
		#[cfg(debug_assertions)]
		if self.get_opcode().argument_size() != u16::BYTE_WIDTH {
			panic!(
				"Due to sheer stupidity the author used the wrong function to obtain the instructions arguments.\nInstruction: {}",
				self.get_opcode()
			)
		}
		u16::read_bytes_at(&self.proc, self.ip + 1).unwrap()
	}
	fn get_bytearg(&self) -> u8 {
		#[cfg(debug_assertions)]
		if self.get_opcode().argument_size() != u8::BYTE_WIDTH {
			panic!(
				"Due to sheer stupidity the author used the wrong function to obtain the instructions arguments.\nInstruction: {}",
				self.get_opcode()
			)
		}
		self.proc[self.ip + 1]
	}
	fn get_symbolarg(&self) -> SymbolId {
		const ARG_SIZE: usize = size_of!(SymbolId);
		let slice: &[u8; ARG_SIZE] = &self.proc[self.ip + 1..self.ip + 1 + ARG_SIZE]
			.try_into()
			.unwrap();
		SymbolId::read_bytes(slice).unwrap()
	}
}
impl StackVM<'_> {
	fn exec_branch(&mut self, jump_if_true: bool) -> Result {
		let position = self.get_index();
		let cond = self.pop_raw()?;
		let Value::Bool(b) = cond.value else {
			type_err!(Type::Bool, cond);
		};
		if b == jump_if_true {
			self.ip = position;
		} else {
			self.inc_ip()?;
		}
		Ok(())
	}

	fn exec_store_global(&mut self) -> Result {
		let index = self.get_u32_arg();
		let val = self.pop()?;
		let slot = self
			.globals
			.get_mut(index as usize)
			.ok_or_else(|| ErrCode::InvalidStackIndex(index as usize).into_vmerr(self.ip))?;
		*slot = val;
		self.inc_ip()?;
		Ok(())
	}

	fn exec_swap_with(&mut self) -> Result {
		let index = self.get_index();
		let value = self.load_const(index);
		if let Some(cur) = self.values.last_mut() {
			*cur = value;
		} else {
			self.push(value);
		}
		self.inc_ip()?;
		Ok(())
	}

	fn exec_set_null(&mut self) -> Result {
		if let Some(cur) = self.values.last_mut() {
			*cur = Value::Null;
		} else {
			self.push(Value::Null);
		}
		self.inc_ip()?;
		Ok(())
	}

	fn exec_loadglobal(&mut self) -> Result {
		let index = self.get_u32_arg();
		// Using .get() for safe access in case of invalid index from codegen
		let val = self
			.globals
			.get(index as usize)
			.cloned()
			.ok_or(ErrCode::InvalidStackIndex(index as usize).into_vmerr(self.ip))?;

		if matches!(val, Value::Undefined) {
			return Err(ErrCode::UsedBeforeInit.into_vmerr(self.ip));
		}
		self.push(val);
		self.inc_ip()?;
		Ok(())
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
}
impl<'a> StackVM<'a> {
	fn peek_some(&self) -> Result<Value> {
		self.values
			.last()
			.copied()
			.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))
	}
	fn peek_some_raw(&self) -> Result<IndexOrigin> {
		let val = self
			.values
			.last()
			.copied()
			.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))?;
		let origin = self
			.value_map
			.last()
			.copied()
			.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))?;
		Ok((val, origin).into())
	}
	fn pop(&mut self) -> Result<Value> {
		self.value_map.pop();
		self.values
			.pop()
			.ok_or(ErrCode::EmptyStack.into_vmerr(self.ip))
	}
	fn pop_raw(&mut self) -> Result<IndexOrigin> {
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
		if matches!(left, Value::ObjectRef(_)) || matches!(right, Value::ObjectRef(_)) {
			return Ok(());
		}
		if mem::discriminant(left) != mem::discriminant(right) {
			return Err(ErrCode::MixedTypes {
				first: (*left).into(),
				last: (*right).into(),
			}
			.into_vmerr(self.ip));
		}

		Ok(())
	}

	fn exec_add_native_obj(&self, left: &dyn NativeTrait, right: Value) -> Result<WholeValue> {
		left.lang_add(right, self)
			.map_err(|err| VmErr::new(self.ip, err))
	}
	fn exec_binary_native_obj(
		&self,
		left: &dyn NativeTrait,
		right: Value,
		op: BinaryOp,
	) -> Result<WholeValue> {
		let result = match op {
			BinaryOp::Sub => left.lang_sub(right, self),
			BinaryOp::Mult => left.lang_mult(right, self),
			BinaryOp::Div => left.lang_div(right, self),
		};
		result.map_err(|err| VmErr::new(self.ip, err))
	}
	fn exec_binary_object(
		&mut self,
		left: IndexOrigin<usize>,
		right: IndexOrigin,
		op: BinaryOp,
	) -> Result<WholeValue> {
		let obj = self.expect_object(left.value, left.origin)?;
		match obj {
			Object::Native(obj) => self.exec_binary_native_obj(obj.deref(), right.value, op),
			Object::String(obj) => self.exec_binary_native_obj(obj, right.value, op),
			Object::List(_) | Object::Class(_) => Err(ErrCode::UnsupportedOperation {
				op: match op {
					BinaryOp::Sub => "-",
					BinaryOp::Mult => "*",
					BinaryOp::Div => "/",
				}
				.to_string(),
				target: Type::Class,
			}
			.into_vmerr(self.ip)),
			Object::Instance(_) => Err(ErrCode::UnsupportedOperation {
				op: match op {
					BinaryOp::Sub => "-",
					BinaryOp::Mult => "*",
					BinaryOp::Div => "/",
				}
				.to_string(),
				target: Type::Custom("instance".to_string()),
			}
			.into_vmerr(self.ip)),
		}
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

			Object::Instance(_inst) => {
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
		self.inc_ip()?;
		Ok(())
	}

	fn exec_sub(&mut self) -> Result {
		impl_binary_op!(self, -, BinaryOp::Sub)
	}
	fn exec_mult(&mut self) -> Result {
		impl_binary_op!(self, *, BinaryOp::Mult)
	}
	fn exec_div(&mut self) -> Result {
		impl_binary_op!(self, /, BinaryOp::Div)
	}
	fn exec_mod(&mut self) -> Result {
		let (lhs, rhs) = self.pop_pair_raw()?;
		self.typecheck_pair(&lhs.value, &rhs.value)?;
		let result = match (lhs, rhs) {
			(
				IndexOrigin {
					value: Value::Int(left),
					..
				},
				IndexOrigin {
					value: Value::Int(right),
					..
				},
			) => Value::Int(left % right),
			(
				IndexOrigin {
					value: Value::Float(left),
					..
				},
				IndexOrigin {
					value: Value::Float(right),
					..
				},
			) => Value::Float(left % right),
			(IndexOrigin { value: val, .. }, _) => {
				return Err(ErrCode::UnsupportedOperation {
					op: "%".to_string(),
					target: val.into(),
				}
				.into_vmerr(self.ip));
			}
		};
		self.push(result);
		self.inc_ip()?;
		Ok(())
	}
	fn compare_object(&mut self, left: IndexOrigin<usize>, right: IndexOrigin) -> Result<Ordering> {
		let left = self.expect_object(left.value, left.origin)?;
		match (left, right) {
			(Object::Native(native), right) => native
				.lang_ord(right.value, self)
				.map_err(|err| VmErr::new(self.ip, err)),
			(Object::String(string), right) => string
				.lang_ord(right.value, self)
				.map_err(|err| VmErr::new(self.ip, err)),
			(Object::Instance(_), _) | (Object::List(_), _) | (Object::Class(_), _) => {
				Err(ErrCode::UnsupportedOperation {
					op: "comparison".to_string(),
					target: left.into(),
				}
				.into_vmerr(self.ip))
			}
		}
	}
	fn compare_value(&mut self, left: &IndexOrigin, right: IndexOrigin) -> Result<Ordering> {
		match (left.value, right.value) {
			(Value::Float(l), Value::Float(r)) => Ok(l.total_cmp(&r)),
			(Value::Int(l), Value::Int(r)) => Ok(l.cmp(&r)),
			(Value::ObjectRef(id), _) => self.compare_object((id, left.origin).into(), right),
			(Value::Bool(l), Value::Bool(r)) => Ok(l.cmp(&r)),
			_ => Err(ErrCode::MixedTypes {
				first: left.value.into(),
				last: right.value.into(),
			}
			.into_vmerr(self.ip)),
		}
	}
	fn exec_greater(&mut self) -> Result {
		let (left, right) = self.pop_pair_raw()?;
		let result = self.compare_value(&left, right)?.is_gt();
		self.push(Value::Bool(result));
		self.inc_ip()?;
		Ok(())
	}
	fn exec_lesser(&mut self) -> Result {
		let (left, right) = self.pop_pair_raw()?;
		let result = self.compare_value(&left, right)?.is_lt();
		self.push(Value::Bool(result));
		self.inc_ip()?;
		Ok(())
	}
	fn exec_greater_eq(&mut self) -> Result {
		let (left, right) = self.pop_pair_raw()?;
		let result = self.compare_value(&left, right)?.is_ge();
		self.push(Value::Bool(result));
		self.inc_ip()?;
		Ok(())
	}
	fn exec_lesser_eq(&mut self) -> Result {
		let (left, right) = self.pop_pair_raw()?;
		let result = self.compare_value(&left, right)?.is_le();
		self.push(Value::Bool(result));
		self.inc_ip()?;
		Ok(())
	}

	fn exec_and(&mut self) -> Result {
		let (left, right) = self.get_bool_pair()?;
		self.push(Value::Bool(left && right));
		self.inc_ip()?;
		Ok(())
	}
	fn exec_or(&mut self) -> Result {
		let (left, right) = self.get_bool_pair()?;
		self.push(Value::Bool(left || right));
		self.inc_ip()?;
		Ok(())
	}
	fn get_bool_pair(&mut self) -> Result<(bool, bool)> {
		let (lhs, rhs) = self.pop_pair_raw()?;
		let Value::Bool(left) = lhs.value else {
			type_err!(Type::Bool, lhs)
		};
		let Value::Bool(right) = rhs.value else {
			type_err!(Type::Bool, rhs)
		};
		Ok((left, right))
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
		self.inc_ip()?;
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
		self.inc_ip()?;
		Ok(())
	}

	fn exec_not(&mut self) -> Result {
		let val = self.pop()?;
		let Value::Bool(b) = val else {
			type_err!(Type::Bool, val, self.ip);
		};
		self.push(Value::Bool(!b));
		self.inc_ip()?;
		Ok(())
	}

	fn exec_null_co(&mut self) -> Result {
		let (lhs, rhs) = self.pop_pair()?;
		if matches!(lhs, Value::Null) {
			self.push(rhs);
		} else {
			self.push(lhs);
		}
		self.inc_ip()?;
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
				self.inc_ip()?;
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

		let mut frame = Frame::new(address, func_data.get_local_count(), self.ip);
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
				type_err!(Type::Function, value, self.ip);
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
			type_err!(Type::ObjectRef, refid);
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
			type_err!(Type::ObjectRef, target);
		};
		let result = match value {
			Value::ObjectRef(value_id) if value_id != id => {
				let [target, value] = self
					.expect_objects_mut([(id, target.origin).into(), (value_id, self.ip).into()])?;
				call_lang_index_mut(target, index, NativeValue::Object(value_id, value))
			}
			value => {
				let target = self.expect_object_mut(id, target.origin)?;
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
			type_err!(Type::ObjectRef, target);
		};
		let obj = &self.objects[ref_id];
		let Object::Class(class) = obj else {
			type_err!(Type::Class, obj, target.origin);
		};
		let ctor_adress = class.ctor_adress;
		//step 2 make instance

		let fields: HashMap<SymbolId, Field> = class
			.fields
			.iter()
			.filter(|&(key, _)| !key.is_static)
			.map(|(key, field)| (key.id, field.clone()))
			.collect();
		let instance = Instance {
			type_id: class.type_id,
			fields,
		};
		let type_id = class.type_id;
		let refid = self.objects.add(instance.into());

		//step 3 call ctor
		let mut ctor_frame = Frame::new_instance_frame(ctor_adress, type_id, self.ip);
		ctor_frame.set(0, refid);
		self.push_frame(ctor_frame)?;
		self.ip = ctor_adress;
		self.load_local(0)?;
		Ok(())
	}
}
impl<'a> StackVM<'a> {
	fn exec_set_prop(&mut self, pops: bool) -> Result {
		let name = self.get_symbolarg();
		let (target, value) = if pops {
			self.pop_pair_raw()?
		} else {
			(self.pop_raw()?, self.peek_some_raw()?)
		};

		let origin = target.origin;
		let Value::ObjectRef(target) = target.value else {
			type_err!(Type::ObjectRef, target);
		};
		let Some(target) = self.objects.get_mut(target) else {
			return Err(ErrCode::InvalidObjectRef(target).into_vmerr(origin));
		};

		match target {
			Object::Instance(instance) => {
				let type_id = instance.type_id;

				let Some(field) = instance.fields.get_mut(&name) else {
					unspec_err!("field not found", self.ip);
				};

				let field_data = field.metadata;
				let has_priv_access = self.call_stack.has_private_access(type_id, self.ip)?;
				if field_data.is_private() && !has_priv_access {
					unspec_err!("tried to access private property", self.ip);
				}
				if !field_data.can_be_set() {
					unspec_err!(
						"tried to assign a value to a already locked readonly property",
						self.ip
					);
				}
				field.value = FieldKind::Property(value.value);
			}
			_ => todo!(),
		}
		self.inc_ip()?;
		Ok(())
	}
	fn prop_from_name(&self, target: IndexOrigin<&Object>, name: SymbolId) -> Result<Value> {
		let (prop, has_priv_access) = match target.value {
			Object::Native(_native_trait) => todo!(),
			Object::Instance(instance) => {
				let has_priv_access = self.can_access_private(instance.type_id)?;
				(instance.fields.get(&name), has_priv_access)
			}
			Object::Class(class) => {
				let has_priv_access = self.can_access_private(class.type_id)?;
				let key = &FieldKey::new(name, true);
				(class.fields.get(key), has_priv_access)
			}
			_ => todo!(),
		};

		let Some(prop) = prop else {
			unspec_err!("field not found", self.ip);
		};
		if prop.metadata.is_private() && !has_priv_access {
			unspec_err!("tried to access private property", self.ip);
		}
		let FieldKind::Property(prop) = prop.value else {
			unspec_err!("tried to access a property instead of calling it", self.ip);
		};
		Ok(prop)
	}
	fn exec_get_prop(&mut self) -> Result {
		let name = self.get_symbolarg();
		let target = self.pop_raw()?;
		let target = self.object_from_value(target)?;
		let value = self.prop_from_name(target, name)?;
		if let Value::ObjectRef(id) = value {
			self.objects
				.inc_ref(id)
				.ok_or(ErrCode::InvalidObjectRef(id).into_vmerr(self.ip))?;
		}
		self.push(value);
		self.inc_ip()?;
		Ok(())
	}
}
impl<'a> StackVM<'a> {
	fn exec_op(&mut self, op: OpCode) -> Result<()> {
		match op {
			OpCode::NoOp => {
				self.inc_ip()?;
				Ok(())
			}
			OpCode::LoadConst => {
				let args = self.get_index();
				self.push_const(args);
				self.inc_ip()?;
				Ok(())
			}
			OpCode::Pop => {
				let val = self.pop()?;
				if let Value::ObjectRef(id) = val {
					self.objects.dec_ref(id);
				}
				self.inc_ip()?;
				Ok(())
			}
			OpCode::Goto => {
				let position = self.get_index();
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
				self.inc_ip()?;
				Ok(())
			}
			OpCode::FlushNull => {
				self.values.clear();
				self.value_map.clear();
				self.push(Value::Null);
				self.inc_ip()?;
				Ok(())
			}

			OpCode::Branch => self.exec_branch(false),
			OpCode::NotBranch => self.exec_branch(true),
			OpCode::StoreGlobal => self.exec_store_global(),
			OpCode::SwapWith => self.exec_swap_with(),
			OpCode::SetNull => self.exec_set_null(),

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
			OpCode::Call0 => self.exec_call(0),
			OpCode::Call1 => self.exec_call(1),
			OpCode::Call2 => self.exec_call(2),
			OpCode::Call3 => self.exec_call(3),
			OpCode::Call4 => self.exec_call(4),

			OpCode::Call => self.exec_call(self.get_bytearg()),
			OpCode::LoadGlobal => self.exec_loadglobal(),
			OpCode::LoadLocal => {
				let args = self.get_u16_arg();
				self.load_local(args)
			}
			OpCode::StoreLocal => {
				let args = self.get_u16_arg();
				self.store_local(args)
			}
			OpCode::Ret => self.exec_ret(),
			OpCode::Index => {
				self.exec_index()?;
				self.inc_ip()?;
				Ok(())
			}
			OpCode::IndexMut => {
				self.exec_index_mut()?;
				self.inc_ip()?;
				Ok(())
			}
			OpCode::MakeList => {
				let len = self.get_index();
				let chunk = self.pop_chunk(len);
				self.push_object(ListObject(chunk));
				self.inc_ip()?;
				Ok(())
			}
			OpCode::GetProperty => self.exec_get_prop(),
			OpCode::SetProperty => self.exec_set_prop(true),
			OpCode::RefSetProperty => self.exec_set_prop(false),
			OpCode::NewInstance => self.exec_new_instance(),

			_ => todo!(),
		}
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
