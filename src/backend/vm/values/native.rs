use crate::backend::vm::{StackVM, values::*};
use derive_more::From;
use std::cmp::Ordering;
impl<T: NativeTrait> From<T> for Object {
	fn from(value: T) -> Self {
		Self::Native(Box::new(value))
	}
}
pub type FuncPtr = fn(ctx: &mut StackVM, args: &[Value]) -> FuncResult;
pub type FuncResult = Result<Value, CallError>;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NativeFunctionError;

impl std::fmt::Display for NativeFunctionError {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.write_str("native function pointer is too large to pack")
	}
}

impl std::error::Error for NativeFunctionError {}

pub type NativeFuncResult<T = Value> = Result<T, NativeCallError>;
type NFuncResult<T = Value> = NativeFuncResult<T>;
pub enum CallError {
	Unspecified(String),
	Major(ErrCode),
}
pub enum NativeCallError {
	MethodNotFound,
	Unspecified(String),
	Major(ErrCode),
}

impl From<CallError> for NativeCallError {
	fn from(value: CallError) -> Self {
		match value {
			CallError::Major(e) => Self::Major(e),
			CallError::Unspecified(e) => Self::Unspecified(e),
		}
	}
}
impl From<NativeCallError> for CallError {
	fn from(value: NativeCallError) -> Self {
		match value {
			NativeCallError::Major(e) => Self::Major(e),
			NativeCallError::Unspecified(e) => Self::Unspecified(e),
			NativeCallError::MethodNotFound => Self::Unspecified("Non existent method".to_owned()),
		}
	}
}
impl From<NativeCallError> for ErrCode {
	fn from(value: NativeCallError) -> Self {
		match value {
			NativeCallError::Major(e) => e,
			NativeCallError::Unspecified(e) => Self::Unspecified(e),
			NativeCallError::MethodNotFound => Self::Unspecified("Non existent method".to_owned()),
		}
	}
}
impl From<CallError> for ErrCode {
	fn from(value: CallError) -> Self {
		match value {
			CallError::Major(e) => e,
			CallError::Unspecified(e) => Self::Unspecified(e),
		}
	}
}
impl<T> From<ErrCode> for NativeFuncResult<T> {
	fn from(value: ErrCode) -> Self {
		Err(NativeCallError::Major(value))
	}
}
impl From<ErrCode> for FuncResult {
	fn from(value: ErrCode) -> Self {
		Err(CallError::Major(value))
	}
}
pub type OperatorResult = Result<WholeValue, NativeCallError>;
#[derive(Debug, From)]
pub enum WholeValue {
	Object(Object),
	Value(Value),
}

#[derive(Debug)]
pub enum NativeValue<'a> {
	Value(Value),
	Object(usize, &'a Object),
}
impl NativeValue<'_> {
	pub fn into_value(self) -> Value {
		match self {
			Self::Value(value) => value,
			Self::Object(id, _) => Value::ObjectRef(id),
		}
	}
}

impl WholeValue {
	pub fn to_value(self, vm: &mut StackVM) -> Value {
		match self {
			Self::Object(obj) => vm.add_object(obj),
			Self::Value(value) => value,
		}
	}
}
pub trait NativeTrait: std::fmt::Debug + Any + dyn_clone::DynClone {
	fn call_native_method(
		&mut self,
		_name: &str,
		_data: Vec<Value>,
		_ctx: &StackVM,
	) -> NativeFuncResult {
		Err(NativeCallError::MethodNotFound)
	}
	#[allow(unused_variables)]
	fn lang_get(&mut self, name: &str, ctx: &StackVM) -> Option<Value> {
		None
	}
	#[inline(always)]
	fn get_typename(&self) -> &'static str {
		std::any::type_name::<Self>()
	}
	fn lang_index(&self, _key: Value, _ctx: &StackVM) -> NativeFuncResult<WholeValue> {
		ErrCode::UnsupportedOperation {
			op: "[x]".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_index_mut(
		&mut self,
		_key: Value,
		_value: NativeValue<'_>,
	) -> NativeFuncResult<Option<WholeValue>> {
		ErrCode::UnsupportedOperation {
			op: "x[y] = z".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_add(&self, _value: Value, _ctx: &StackVM) -> OperatorResult {
		ErrCode::UnsupportedOperation {
			op: "x + y".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_sub(&self, _value: Value, _ctx: &StackVM) -> OperatorResult {
		ErrCode::UnsupportedOperation {
			op: "x - y".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_mult(&self, _value: Value, _ctx: &StackVM) -> OperatorResult {
		ErrCode::UnsupportedOperation {
			op: "x * y".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_div(&self, _value: Value, _ctx: &StackVM) -> OperatorResult {
		ErrCode::UnsupportedOperation {
			op: "x / y".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_eq(&self, _value: Value, _ctx: &StackVM) -> NFuncResult<bool> {
		ErrCode::UnsupportedOperation {
			op: "x == y".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_ord(&self, _value: Value, _ctx: &StackVM) -> NFuncResult<Ordering> {
		ErrCode::UnsupportedOperation {
			op: "x > y; x < y; x <= y; x > y".to_string(),
			target: Type::Custom(self.get_typename().to_owned()),
		}
		.into()
	}
	fn lang_repr(&self) -> String {
		String::new()
	}
	fn get_type_id(&self) -> std::any::TypeId {
		self.type_id()
	}
}
dyn_clone::clone_trait_object!(NativeTrait);

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct NativeFunction(u64);

impl NativeFunction {
	pub const VARIADIC_VALUE: u8 = u8::MAX;
	pub const MAX_PTR_SIZE: u64 = u64::MAX << 8;
	#[inline(always)]
	pub fn new(func: FuncPtr, param_count: u8) -> Result<Self, NativeFunctionError> {
		let ptr_value = func as usize as u64;

		if ptr_value > Self::MAX_PTR_SIZE {
			return Err(NativeFunctionError);
		}
		let packed_value = param_count as u64 | ptr_value << 8;
		Ok(Self(packed_value))
	}
	#[inline(always)]
	unsafe fn get_func_ptr(&self) -> FuncPtr {
		let ptr = (self.0 >> 8) as *const ();
		unsafe { std::mem::transmute(ptr) }
	}
	pub const fn get_param_count(&self) -> u8 {
		(self.0 & !Self::MAX_PTR_SIZE) as u8
	}
	#[inline(always)]
	pub fn call(&self, ctx: &mut StackVM, args: &[Value]) -> FuncResult {
		let fn_ptr = unsafe { self.get_func_ptr() };
		(fn_ptr)(ctx, args)
	}
	#[inline(always)]
	pub fn new_variadic(func: FuncPtr) -> Result<Self, NativeFunctionError> {
		Self::new(func, Self::VARIADIC_VALUE)
	}
	///Determines if a given parameter length is the accepted parameter count
	pub const fn is_arglen_valid(&self, arg_len: u8) -> bool {
		self.is_variadic() || arg_len == self.get_param_count()
	}

	pub const fn is_variadic(&self) -> bool {
		self.get_param_count() == Self::VARIADIC_VALUE
	}
}
impl From<NativeFunction> for Value {
	fn from(value: NativeFunction) -> Self {
		Self::NativeFunction(value)
	}
}
