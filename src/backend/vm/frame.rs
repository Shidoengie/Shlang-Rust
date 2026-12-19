use std::ops::{Index, IndexMut};

use crate::{
	backend::vm::{
		error::{ErrCode, VmErr},
		values::FuncData,
	},
	collections::NonMaxU32,
};

use super::values::Value;
#[derive(Debug)]
pub struct Frame {
	pub parent_class: Option<NonMaxU32>,
	pub address: usize,
	pub ret_address: usize,
	pub locals: Box<[Value]>,
}
impl Frame {
	pub fn new(address: usize, local_count: u16, ret_address: usize) -> Self {
		Self {
			parent_class: None,
			address,
			ret_address,
			locals: vec![Value::Undefined; local_count as usize].into_boxed_slice(),
		}
	}
	pub fn new_toplevel(local_count: u16) -> Self {
		Self {
			parent_class: None,
			address: 0,
			ret_address: 0,
			locals: vec![Value::Undefined; local_count as usize].into_boxed_slice(),
		}
	}
	pub fn new_instance_frame(address: usize, parent_class: NonMaxU32, ret_address: usize) -> Self {
		Self {
			parent_class: Some(parent_class),
			address: 0,
			ret_address: 0,
			locals: vec![Value::Undefined; 1usize].into_boxed_slice(),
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
	pub fn expect_frame(&self, location: usize) -> Result<&Frame, VmErr> {
		let Some(frame) = self.peek() else {
			return Err(ErrCode::ExpectedStackFrame.into_vmerr(location));
		};
		Ok(frame)
	}
	pub fn expect_frame_mut(&mut self, location: usize) -> Result<&mut Frame, VmErr> {
		let Some(frame) = self.peek_mut() else {
			return Err(ErrCode::ExpectedStackFrame.into_vmerr(location));
		};
		Ok(frame)
	}
	pub fn has_private_access(&self, type_id: NonMaxU32, origin: usize) -> Result<bool, VmErr> {
		let frame = self.expect_frame(origin)?;
		Ok(frame.parent_class.is_some_and(|parent| parent == type_id))
	}
}
