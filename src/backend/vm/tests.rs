use crate::backend::{
	Runtime,
	vm::{self, values::Value},
};

use test_file_macro::test_file;
pub fn run_expr(input: &str) -> vm::Result<Vec<Value>> {
	let bytecode = Runtime::default().assemble_expr(input).unwrap();
	let mut vm = bytecode.new_vm();
	vm.exec()?;
	Ok(vm.values)
}
test_file!(vm_expr, run_expr, "src/backend/vm/tests.shlang");

#[test]
fn string_objects_support_operators_and_builtins() {
	assert!(matches!(
		run_expr(r#""ab" + "cd" == "abcd""#).unwrap().as_slice(),
		[Value::Bool(true)]
	));
	assert!(matches!(
		run_expr(r#"str_len("hello")"#).unwrap().as_slice(),
		[Value::Int(5)]
	));
	assert!(matches!(
		run_expr(r#"parse_str("42")"#).unwrap().as_slice(),
		[Value::Int(42)]
	));
	assert!(matches!(
		run_expr(r#"parse_str("2.5")"#).unwrap().as_slice(),
		[Value::Float(value)] if *value == 2.5
	));
}
