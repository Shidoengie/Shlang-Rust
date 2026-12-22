use std::{
	any::Any,
	cmp::Ordering,
	collections::HashMap,
	fmt::{self, Write},
};
mod native;
mod objects;
use crate::{
	backend::vm::error::{ErrCode, Type},
	collections::{NonMaxU32, sorted_debug_map},
	symbols::{FieldKey, SymbolId},
};
use derive_more::From;
pub use native::*;
pub use objects::*;

use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, Default, Deserialize, Serialize, PartialEq)]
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
	pub fn lang_debug_fmt(&self, f: &mut impl Write, objects: &[Object]) -> std::fmt::Result {
		match self {
			Self::Bool(v) => write!(f, "{v}"),
			Self::ObjectRef(v) => match objects.get(*v) {
				Some(Object::String(string)) => write!(f, "{:?}", string.as_str()),
				_ => write!(f, "<object@{v}>"),
			},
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
impl NativeTrait for i64 {
	fn lang_add(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Int(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Int(*self + right).into())
	}
	fn lang_sub(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Int(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Int(*self - right).into())
	}
	fn lang_mult(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Int(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Int(*self * right).into())
	}
	fn lang_div(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Int(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Int(*self / right).into())
	}
	fn lang_eq(&self, value: Value, _ctx: &super::StackVM) -> NativeFuncResult<bool> {
		let Value::Int(right) = value else {
			return Ok(false);
		};
		Ok(*self == right)
	}
	fn lang_ord(&self, value: Value, _ctx: &super::StackVM) -> NativeFuncResult<Ordering> {
		let Value::Int(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: value.into(),
			}
			.into();
		};
		Ok(self.cmp(&right))
	}

	fn get_typename(&self) -> &'static str {
		"int"
	}
	fn lang_repr(&self) -> String {
		format!("{self}")
	}
}

impl NativeTrait for f64 {
	fn lang_add(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Float(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Float,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Float(*self + right).into())
	}
	fn lang_sub(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Float(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Float,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Float(*self - right).into())
	}
	fn lang_mult(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Float(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Float,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Float(*self * right).into())
	}
	fn lang_div(&self, value: Value, _ctx: &super::StackVM) -> OperatorResult {
		let Value::Float(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Float,
				got: value.into(),
			}
			.into();
		};
		Ok(Value::Float(*self / right).into())
	}
	fn lang_eq(&self, value: Value, _ctx: &super::StackVM) -> NativeFuncResult<bool> {
		let Value::Float(right) = value else {
			return Ok(false);
		};
		Ok(*self == right)
	}
	fn lang_ord(&self, value: Value, _ctx: &super::StackVM) -> NativeFuncResult<Ordering> {
		let Value::Float(right) = value else {
			return ErrCode::InvalidType {
				expected: Type::Float,
				got: value.into(),
			}
			.into();
		};
		Ok(self.total_cmp(&right))
	}
	fn get_typename(&self) -> &'static str {
		"float"
	}
	fn lang_repr(&self) -> String {
		format!("{self}")
	}
}

impl NativeTrait for bool {
	fn lang_eq(&self, value: Value, _ctx: &super::StackVM) -> NativeFuncResult<bool> {
		let Value::Bool(right) = value else {
			return Ok(false);
		};
		Ok(*self == right)
	}
	fn get_typename(&self) -> &'static str {
		"bool"
	}
	fn lang_repr(&self) -> String {
		format!("{self}")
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

#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq)]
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
	pub type_id: NonMaxU32,
	pub name: Option<SymbolId>,
	pub fields: HashMap<FieldKey, Field>,
	pub ctor_adress: usize,
}
impl fmt::Debug for Class {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_struct("Class")
			.field("name", &self.name)
			.field("fields", &sorted_debug_map(&self.fields))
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
	const PRIVATE: u8 = 0b00000001;
	const READONLY: u8 = 0b00000010;
	const IS_SET: u8 = 0b00000100;
	pub fn new(is_private: bool, is_readonly: bool) -> Self {
		let mut data = 0u8;
		if is_private {
			data |= Self::PRIVATE;
		}
		if is_readonly {
			data |= Self::READONLY;
		}
		Self(data)
	}
	pub const fn is_private(&self) -> bool {
		(self.0 & Self::PRIVATE) != 0
	}
	pub const fn is_readonly(&self) -> bool {
		(self.0 & Self::READONLY) != 0
	}
	pub const fn is_set(&self) -> bool {
		(self.0 & Self::IS_SET) != 0
	}
	pub const fn lock(&mut self) {
		self.0 |= Self::IS_SET
	}
	pub const fn unlock(&mut self) {
		self.0 &= !Self::IS_SET
	}
	pub const fn can_be_set(&self) -> bool {
		!(self.is_readonly()) || self.is_readonly() && !self.is_set()
	}
}

#[derive(Clone, Deserialize, Serialize)]
pub struct Instance {
	pub type_id: NonMaxU32,
	pub fields: HashMap<SymbolId, Field>,
}
impl fmt::Display for Instance {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		write!(f, "<instance#{}>", self.type_id)
	}
}
impl fmt::Debug for Instance {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_struct("Instance")
			.field("type_id", &self.type_id)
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
	use super::{FuncData, Object, StringObj, Value};

	#[test]
	fn test_funcdata_packing() {
		let data = FuncData::new(20, 2);
		assert_eq!(data.get_local_count(), 20);
		assert!(data.get_param_count() == 2);
	}

	#[test]
	fn test_lang_debug_fmt_string() {
		let objects = [Object::String(StringObj::from("hello\n"))];
		let mut output = String::new();

		Value::ObjectRef(0)
			.lang_debug_fmt(&mut output, &objects)
			.unwrap();

		assert_eq!(output, "\"hello\\n\"");
	}
}
