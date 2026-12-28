use crate::{
	backend::{
		Runtime,
		instructions::{ByteCode, OpCode},
		vm::{
			self,
			values::{Field, FieldData, FieldKind, Instance, Object, Value},
		},
	},
	collections::{FileId, NonMaxU32, SpanMap},
	hashmap,
	symbols::{SymbolId, SymbolSet},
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

// #[test]
// fn test_get_property_op() {
// 	let symbols = SymbolSet::from_vars(&["foo"]);
// 	let foo_id = SymbolId::new(0).unwrap();
// 	let field_value = Value::Int(40);
// 	let foo_field = Field {
// 		value: FieldKind::Property(field_value.clone()),
// 		metadata: FieldData::new(false, false),
// 	};
// 	use OpCode::*;
// 	let bytecode = ByteCode {
// 		file_id: FileId::ANON,
// 		ops: vec![LoadGlobal, GetProperty].into_boxed_slice(),
// 		op_args: vec![0, 0].into_boxed_slice(),
// 		globals: vec![].into_boxed_slice(),
// 		const_pool: vec![].into_boxed_slice(),
// 		object_pool: vec![Object::Instance(Instance {
// 			type_id: NonMaxU32::ZERO,
// 			fields: hashmap![(foo_id) => foo_field],
// 		})]
// 		.into_boxed_slice(),
// 		symbol_pool: symbols.into_packed(),
// 		global_count: 1,
// 		local_count: 0,
// 		span_map: SpanMap::new(),
// 	};
// 	let mut vm = bytecode.new_vm();
// 	vm.globals = vec![Value::ObjectRef(0)].into_boxed_slice();

// 	vm.exec().expect("Failed to execute code");
// 	let output = vm.values.last().expect("Value stack was empty");
// 	assert_eq!(field_value, *output);
// }
