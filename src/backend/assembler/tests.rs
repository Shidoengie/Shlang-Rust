use test_file_macro::test_file;

use crate::{
	backend::{Runtime, instructions::ByteCode},
	lang_errors::LangError,
};

fn assemble_expr<'a>(input: &'a str) -> Result<ByteCode<'a>, Box<dyn LangError>> {
	let mut compiler = Runtime::new();
	compiler.assemble(input)
}
test_file!(
	assembler,
	assemble_expr,
	"src/backend/assembler/tests.shlang"
);
