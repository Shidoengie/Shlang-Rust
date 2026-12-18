use rayon::{iter::ParallelIterator as _, str::ParallelString};
use std::cmp::Ordering;

use crate::backend::vm::{
	StackVM,
	values::{Object, *},
};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ListObject(pub Vec<Value>);
impl ListObject {
	pub(crate) fn set_index(&mut self, key: Value, value: Value) -> NativeFuncResult<()> {
		let Value::Int(key) = key else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: key.into(),
			}
			.into();
		};
		if key < 0 || key as usize >= self.0.len() {
			return ErrCode::IndexOutOfBounds.into();
		}
		self.0[key as usize] = value;
		Ok(())
	}
}
impl NativeTrait for ListObject {
	fn call_native_method(
		&mut self,
		_name: &str,
		_data: Vec<Value>,
		_ctx: &StackVM,
	) -> NativeFuncResult {
		todo!()
	}
	fn get_typename(&self) -> &'static str {
		"List"
	}
	fn lang_index_mut(
		&mut self,
		key: Value,
		value: NativeValue<'_>,
	) -> NativeFuncResult<Option<WholeValue>> {
		self.set_index(key, value.into_value())?;
		Ok(None)
	}
	fn lang_index(&self, key: Value, _ctx: &StackVM) -> OperatorResult {
		let Value::Int(key) = key else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: key.into(),
			}
			.into();
		};
		if key < 0 {
			return ErrCode::IndexOutOfBounds.into();
		}
		let key = key as usize;
		let Some(val) = self.0.get(key) else {
			return ErrCode::IndexOutOfBounds.into();
		};
		Ok(val.clone().into())
	}
}
#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct StringObj(Box<str>);
impl StringObj {
	pub fn as_str(&self) -> &str {
		&self.0
	}

	fn from_value<'a>(value: Value, ctx: &'a StackVM) -> Result<&'a Self, NativeCallError> {
		let Value::ObjectRef(ref_id) = value else {
			return ErrCode::InvalidType {
				expected: Type::String,
				got: value.into(),
			}
			.into();
		};
		let Some(obj) = ctx.get_object(ref_id) else {
			return ErrCode::InvalidObjectRef(ref_id).into();
		};
		let Object::String(content) = obj else {
			return ErrCode::InvalidType {
				expected: Type::String,
				got: obj.into(),
			}
			.into();
		};
		Ok(content)
	}
}
impl<'a> From<&'a str> for StringObj {
	fn from(value: &'a str) -> Self {
		Self(value.to_owned().into_boxed_str())
	}
}
impl From<char> for StringObj {
	fn from(value: char) -> Self {
		Self(value.to_string().into_boxed_str())
	}
}
impl From<String> for StringObj {
	fn from(value: String) -> Self {
		Self(value.into_boxed_str())
	}
}
impl NativeTrait for StringObj {
	fn call_native_method(
		&mut self,
		name: &str,
		data: Vec<Value>,
		ctx: &StackVM,
	) -> NativeFuncResult {
		todo!()
	}
	fn get_typename(&self) -> &'static str {
		"String"
	}

	fn lang_get(&mut self, _name: &str, _ctx: &StackVM) -> Option<Value> {
		None
	}

	fn lang_index(&self, key: Value, _ctx: &StackVM) -> OperatorResult {
		let Value::Int(index) = key else {
			return ErrCode::InvalidType {
				expected: Type::Int,
				got: key.into(),
			}
			.into();
		};
		if index < 0 {
			return ErrCode::IndexOutOfBounds.into();
		}
		if self.0.is_ascii() {
			let index = index as usize;
			if index >= self.0.len() {
				return ErrCode::IndexOutOfBounds.into();
			}
			let ch = &self.0[index..index + 1];
			let content = StringObj::from(ch);
			return Ok(Object::String(content).into());
		}
		let Some((_, ch)) = self
			.0
			.par_char_indices()
			.find_first(|(idx, _)| *idx == index as usize)
		else {
			return ErrCode::IndexOutOfBounds.into();
		};
		let content = StringObj::from(ch);
		return Ok(Object::String(content).into());
	}
	fn lang_add(&self, value: Value, ctx: &StackVM) -> OperatorResult {
		let content = Self::from_value(value, ctx)?;
		let left = self.0.to_string();
		let joined = left + &content.0;
		let res = Self::from(joined);
		Ok(Object::String(res).into())
	}
	fn lang_eq(&self, value: Value, ctx: &StackVM) -> NativeFuncResult<bool> {
		let Value::ObjectRef(ref_id) = value else {
			return Ok(false);
		};
		let Some(object) = ctx.get_object(ref_id) else {
			return ErrCode::InvalidObjectRef(ref_id).into();
		};
		Ok(matches!(object, Object::String(other) if self.0 == other.0))
	}
	fn lang_ord(&self, value: Value, ctx: &StackVM) -> NativeFuncResult<Ordering> {
		let right = match value {
			Value::ObjectRef(ref_id) => {
				let Some(Object::String(right)) = ctx.get_object(ref_id) else {
					return ErrCode::InvalidType {
						expected: Type::String,
						got: value.into(),
					}
					.into();
				};
				right
			}
			value => {
				return ErrCode::InvalidType {
					expected: Type::String,
					got: value.into(),
				}
				.into();
			}
		};
		Ok(self.0.cmp(&right.0))
	}
	fn lang_index_mut(
		&mut self,
		_key: Value,
		_value: NativeValue<'_>,
	) -> NativeFuncResult<Option<WholeValue>> {
		todo!()
	}

	fn lang_repr(&self) -> String {
		self.0.to_string()
	}

	fn get_type_id(&self) -> std::any::TypeId {
		self.type_id()
	}
}
