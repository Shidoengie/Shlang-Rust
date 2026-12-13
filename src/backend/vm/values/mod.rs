use std::{
	any::Any,
	collections::HashMap,
	fmt::{self, Write},
};
mod native;
mod objects;
use crate::{
	backend::vm::error::{ErrCode, Type},
	collections::sorted_debug_map,
	symbols::SymbolId,
};
use derive_more::From;
pub use native::*;
pub use objects::*;

use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Default, Deserialize, Serialize)]
pub enum Value {
	#[default]
	Undefined,
	Null,
	Int(i64),
	Float(f64),
	Bool(bool),
	Function {
		address: usize,
		data: FuncData,
	},
	#[serde(skip)]
	NativeFunction(NativeFunction),
	ObjectRef(usize),
}
impl Value {
	pub fn lang_debug_fmt(&self, f: &mut impl Write) -> std::fmt::Result {
		match self {
			Self::Bool(v) => write!(f, "{v}"),
			Self::ObjectRef(v) => write!(f, "<object@{v}>"),
			Self::Int(v) => write!(f, "{v}i"),
			Self::Float(v) => write!(f, "{v}f"),

			Self::Null => write!(f, "null"),
			Self::Undefined => write!(f, "undefined"),
			Self::Function { address, data: _ } => write!(f, "<function@{address}>"),
			Self::NativeFunction(_) => write!(f, "<nativefunction>"),
		}
	}
}
impl fmt::Display for Value {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Self::Bool(v) => write!(f, "{v}"),
			Self::Int(v) => write!(f, "{v}"),
			Self::Float(v) => write!(f, "{v}"),
			Self::ObjectRef(v) => write!(f, "<object@{v}>"),
			Self::Null => write!(f, "null"),
			Self::Undefined => write!(f, "undefined"),
			Self::Function { address, data: _ } => write!(f, "<function@{address}>"),
			Self::NativeFunction(_) => write!(f, "<nativefunction>"),
		}
	}
}

#[derive(Debug, Clone, Copy, Deserialize, Serialize)]
pub struct Function {
	pub address: usize,
	pub data: FuncData,
}
impl From<Function> for Value {
	fn from(value: Function) -> Self {
		Self::Function {
			address: value.address,
			data: value.data,
		}
	}
}

#[derive(Debug, Clone, Copy, Deserialize, Serialize)]
pub struct FuncData(u32);
impl FuncData {
	pub const fn new(local_count: u16, param_count: u8) -> Self {
		Self(((local_count as u32) << 8) | param_count as u32)
	}

	pub const fn get_local_count(&self) -> u16 {
		(self.0 >> 8) as u16
	}

	pub const fn get_param_count(&self) -> u8 {
		(self.0 & u8::MAX as u32) as u8
	}
}

#[derive(Clone, Deserialize, Serialize)]
pub struct Class {
	pub name: Option<SymbolId>,
	pub static_fields: HashMap<SymbolId, Field>,
	pub instance_fields: HashMap<SymbolId, Field>,
	pub ctor_adress: usize,
}
impl fmt::Debug for Class {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_struct("Class")
			.field("name", &self.name)
			.field("static_fields", &sorted_debug_map(&self.static_fields))
			.field("instance_fields", &self.instance_fields)
			.field("ctor_adress", &self.ctor_adress)
			.finish()
	}
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct Field {
	pub value: FieldKind,
	pub metadata: FieldData,
}
/// This is temporary and will get replaced with a vtable
#[derive(Debug, Clone, Deserialize, Serialize)]
pub enum FieldKind {
	Property(Value),
	Method(Function),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Deserialize, Serialize)]
pub struct FieldData(u8);
impl FieldData {
	pub const PRIVATE: Self = FieldData(1 << 0);
	pub const READONLY: Self = FieldData(1 << 1);

	pub fn new(is_private: bool, is_readonly: bool) -> Self {
		let mut data = 0u8;
		if is_private {
			data |= Self::PRIVATE.0;
		}
		if is_readonly {
			data |= Self::READONLY.0;
		}
		Self(data)
	}
	pub const fn is_private(&self) -> bool {
		(self.0 & Self::PRIVATE.0) != 0
	}
	pub const fn is_readonly(&self) -> bool {
		(self.0 & Self::READONLY.0) != 0
	}
}

#[derive(Clone, Deserialize, Serialize)]
pub struct Instance {
	pub name: Option<SymbolId>,
	pub fields: HashMap<SymbolId, Field>,
}
impl fmt::Debug for Instance {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_struct("Instance")
			.field("name", &self.name)
			.field("fields", &sorted_debug_map(&self.fields))
			.finish()
	}
}

#[derive(Debug, Deserialize, Serialize, From)]
pub enum Object {
	#[serde(skip)]
	#[from(ignore)]
	Native(Box<dyn NativeTrait>),
	Instance(Instance),
	Class(Class),
	#[from(ignore)]
	List(ListObject),
	#[from(ignore)]
	String(StringObj),
}
#[cfg(test)]
mod tests {
	use super::FuncData;

	#[test]
	fn test_funcdata_packing() {
		let data = FuncData::new(20, 2);
		assert_eq!(data.get_local_count(), 20);
		assert!(data.get_param_count() == 2);
	}
}
