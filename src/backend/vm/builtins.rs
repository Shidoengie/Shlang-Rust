//! This module is temporary, as it is not the ideal solution.
//! It will get replaced with FFI.

use std::io::{self, Write};

use crate::backend::vm::values::{FuncPtr, Object};

use super::values::{NativeFunction, Value};

pub fn get_builtins() -> Vec<Value> {
	vec![
		NativeFunction::new_variadic(NATIVE_INPUT).unwrap().into(),
		NativeFunction::new_variadic(NATIVE_PRINTLN).unwrap().into(),
		NativeFunction::new(STR_LEN, 1).unwrap().into(),
		NativeFunction::new(PARSE_STR, 1).unwrap().into(),
	]
}
pub const PARSE_STR: FuncPtr = |vm, args| {
	let Value::ObjectRef(ref_id) = &args[0] else {
		return Ok(Value::Null);
	};
	let ref_id = *ref_id;
	let Some(Object::String(content)) = vm.get_object(ref_id) else {
		return Ok(Value::Null);
	};
	let Ok(result) = content.parse::<f64>() else {
		return Ok(Value::Null);
	};
	if result.fract() == 0.0 {
		return Ok(Value::Int(result as i64));
	}
	Ok(Value::Float(result))
};
pub const STR_LEN: FuncPtr = |_, args| {
	let Value::String(string) = &args[0] else {
		return Ok(Value::Null);
	};
	Ok(Value::Int(string.len() as i64))
};
pub const NATIVE_PRINTLN: FuncPtr = |_, args| {
	if args.is_empty() {
		println!();
		return Ok(Value::Null);
	}
	for value in args {
		print!("{} ", value);
	}
	println!();
	Ok(Value::Null)
};
pub const NATIVE_INPUT: FuncPtr = |_, args| {
	if !args.is_empty() {
		for value in args {
			print!("{} ", value);
		}

		io::stdout().flush().unwrap();
	}
	let mut result = String::new();
	let read = io::stdin().read_line(&mut result);
	if read.is_err() {
		result = "".to_string()
	}
	result = result.trim().to_owned();
	Ok(Value::String(result))
};
