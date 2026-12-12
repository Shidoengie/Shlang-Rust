//! This module is temporary, as it is not the ideal solution.
//! It will get replaced with FFI.

use std::io::{self, Write};

use crate::backend::vm::values::{FuncPtr, Object, StringObj};
use crate::backend::vm::StackVM;

use super::values::{NativeFunction, Value};

pub fn get_builtins() -> Vec<Value> {
	vec![
		NativeFunction::new_variadic(NATIVE_INPUT).unwrap().into(),
		NativeFunction::new_variadic(NATIVE_PRINTLN).unwrap().into(),
		NativeFunction::new(STR_LEN, 1).unwrap().into(),
		NativeFunction::new(PARSE_STR, 1).unwrap().into(),
	]
}
fn display_value(vm: &StackVM, value: &Value) -> String {
	match value {
		Value::ObjectRef(ref_id) => match vm.get_object(*ref_id) {
			Some(Object::String(string)) => string.as_str().to_owned(),
			_ => value.to_string(),
		},
		_ => value.to_string(),
	}
}
pub const PARSE_STR: FuncPtr = |vm, args| {
	let Value::ObjectRef(ref_id) = &args[0] else {
		return Ok(Value::Null);
	};
	let ref_id = *ref_id;
	let Some(Object::String(content)) = vm.get_object(ref_id) else {
		return Ok(Value::Null);
	};

	let Ok(result) = content.as_str().parse::<f64>() else {
		return Ok(Value::Null);
	};
	if result.fract() == 0.0 {
		return Ok(Value::Int(result as i64));
	}
	Ok(Value::Float(result))
};
pub const STR_LEN: FuncPtr = |vm, args| {
	let Value::ObjectRef(ref_id) = &args[0] else {
		return Ok(Value::Null);
	};
	let Some(Object::String(string)) = vm.get_object(*ref_id) else {
		return Ok(Value::Null);
	};
	Ok(Value::Int(string.as_str().len() as i64))
};
pub const NATIVE_PRINTLN: FuncPtr = |vm, args| {
	if args.is_empty() {
		println!();
		return Ok(Value::Null);
	}
	for value in args {
		print!("{} ", display_value(vm, value));
	}
	println!();
	Ok(Value::Null)
};
pub const NATIVE_INPUT: FuncPtr = |vm, args| {
	if !args.is_empty() {
		for value in args {
			print!("{} ", display_value(vm, value));
		}

		io::stdout().flush().unwrap();
	}
	let mut result = String::new();
	let read = io::stdin().read_line(&mut result);
	if read.is_err() {
		result = "".to_string()
	}
	result = result.trim().to_owned();
	Ok(vm.add_object(Object::String(StringObj::from(result))))
};
