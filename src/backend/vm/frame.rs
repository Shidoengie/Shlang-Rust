use std::ops::{Index, IndexMut};

use crate::backend::vm::values::FuncData;

use super::values::{Function, Value};
#[derive(Debug)]
pub struct Frame {
	pub address: usize,
	pub func_data: FuncData,
	pub ret_address: usize,
	pub locals: Box<[Value]>,
}
#[allow(unused)]
impl Frame {
	pub fn new(address: usize, func_data: FuncData, ret_address: usize) -> Self {
		let local_count: usize = func_data.get_local_count().into();
		Self {
			address,
			func_data,
			ret_address,
			locals: vec![Value::Undefined; local_count].into_boxed_slice(),
		}
	}
	pub fn new_toplevel(local_count: u16) -> Self {
		let func_data = FuncData::new(local_count, 0);
		Self {
			address: 0,
			func_data,
			ret_address: 0,
			locals: vec![Value::Undefined; local_count as usize].into_boxed_slice(),
		}
	}
	/// Gets a local variable from a given index
	pub fn get(&self, index: usize) -> Option<&Value> {
		self.locals.get(index)
	}
	pub fn get_mut(&mut self, index: usize) -> Option<&mut Value> {
		self.locals.get_mut(index)
	}
	pub fn set(&mut self, index: usize, value: Value) {
		self[index] = value;
	}
	pub fn set_values(&mut self, list: &[Value]) {
		for (i, val) in list.iter().enumerate() {
			self.locals[i] = val.clone();
		}
	}
}
impl Index<usize> for Frame {
	type Output = Value;
	fn index(&self, index: usize) -> &Self::Output {
		&self.locals[index]
	}
}
impl IndexMut<usize> for Frame {
	fn index_mut(&mut self, index: usize) -> &mut Self::Output {
		&mut self.locals[index]
	}
}
#[derive(Debug)]
pub struct CallStack<const MAX: usize = 10_000> {
	inner: Vec<Frame>,
}
#[allow(unused)]
impl<const MAX: usize> CallStack<MAX> {
	pub const MAX: usize = MAX;
	pub fn new() -> Self {
		Self {
			inner: Vec::with_capacity(MAX),
		}
	}
	pub fn push(&mut self, frame: Frame) -> Result<(), Frame> {
		if self.inner.len() == MAX {
			return Err(frame);
		}
		self.inner.push(frame);
		Ok(())
	}
	pub fn pop(&mut self) -> Option<Frame> {
		self.inner.pop()
	}
	pub fn peek(&self) -> Option<&Frame> {
		self.inner.last()
	}
	pub fn peek_mut(&mut self) -> Option<&mut Frame> {
		self.inner.last_mut()
	}
}
