use std::ops::Index;

use slab::Slab;

use crate::backend::vm::values::*;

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
	pub(crate) items: Slab<ManagedObject>,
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
	pub fn has(&self, id: usize) -> bool {
		self.items.contains(id)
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
