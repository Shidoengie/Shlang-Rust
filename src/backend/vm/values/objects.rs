use rayon::{iter::ParallelIterator as _, str::ParallelString};

use crate::backend::vm::{StackVM, values::*};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ListObject(pub Vec<Value>);
impl NativeTrait for ListObject {
	fn call_native_method(
		&mut self,
		_name: &str,
		_ctx: &mut StackVM,
		_data: Vec<Value>,
	) -> NativeFuncResult {
		todo!()
	}
	fn get_typename(&self) -> &'static str {
		"List"
	}
	fn lang_index_mut(
		&mut self,
		key: Value,
		value: Value,
		_ctx: &mut StackVM,
	) -> NativeFuncResult<()> {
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
		let key = key as usize;
		self.0[key] = value;
		Ok(())
	}
	fn lang_index(&self, key: Value, _ctx: &mut StackVM) -> NativeFuncResult {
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
		Ok(val.clone())
	}
}
#[derive(Debug, Deserialize, Serialize)]
pub struct StringObj(Box<str>);
impl StringObj {
	fn inject(self, vm: &mut StackVM) -> Value {
		let obj = Object::String(self);
		vm.add_object(obj)
	}
	fn from_value<'a>(value: Value, ctx: &'a mut StackVM) -> NativeFuncResult<&'a Self> {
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
		ctx: &mut StackVM,
		data: Vec<Value>,
	) -> NativeFuncResult {
		todo!()
	}
	fn get_typename(&self) -> &'static str {
		"String"
	}

	fn lang_get(&mut self, _name: &str, _ctx: &mut StackVM) -> Option<Value> {
		None
	}

	fn lang_index(&self, key: Value, ctx: &mut StackVM) -> NativeFuncResult {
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
			return Ok(content.inject(ctx));
		}
		let Some((_, ch)) = self
			.0
			.par_char_indices()
			.find_first(|(idx, _)| *idx == index as usize)
		else {
			return ErrCode::IndexOutOfBounds.into();
		};
		let content = StringObj::from(ch);
		return Ok(content.inject(ctx));
	}
	fn lang_add(&self, value: Value, ctx: &mut StackVM) -> NativeFuncResult {
		let content = Self::from_value(value, ctx)?;
		let left = self.0.to_string();
		let joined = left + &content.0;
		let res = Self::from(joined);
		Ok(res.inject(ctx))
	}
	fn lang_index_mut(
		&mut self,
		_key: Value,
		_value: Value,
		_ctx: &mut StackVM,
	) -> NativeFuncResult<()> {
		ErrCode::UnsupportedOperation {
			op: "x[y] = z".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}

	fn lang_repr(&self) -> String {
		self.0.to_string()
	}

	fn get_type_id(&self) -> std::any::TypeId {
		self.type_id()
	}
}
