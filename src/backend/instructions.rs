use crate::{
	backend::vm::values::*,
	collections::{FileId, SpanMap},
	symbols::{SymbolArray, SymbolId},
	utils::compact_iter_debug,
};

use serde::{Deserialize, Deserializer, Serialize, Serializer, de::Error};
use std::fmt::{Debug, Display, Write};
use variant_name::VariantName;

#[derive(Deserialize, Serialize)]
#[serde(bound(deserialize = "'de: 'a"))]
pub struct ByteCode<'a> {
	pub file_id: FileId,
	pub ops: Box<[OpCode]>,
	pub op_args: Box<[u64]>,
	pub span_map: SpanMap,
	pub global_count: usize,
	pub local_count: u16,
	pub globals: Box<[Value]>,
	pub const_pool: Box<[Value]>,
	pub object_pool: Box<[Object]>,
	pub symbol_pool: SymbolArray<'a>,
}

impl Debug for ByteCode<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.debug_struct("ByteCode")
			.field("file_id", &self.file_id)
			.field("op_args", &self.op_args)
			.field("span_map", &self.span_map)
			.field("global_count", &self.global_count)
			.field("local_count", &self.local_count)
			.field("globals", &self.globals)
			.field("const_pool", &self.const_pool)
			.field("symbol_pool", &self.symbol_pool)
			.field("object_pool", &self.object_pool)
			.finish()?;
		write!(f, " = ")?;
		let mut arg_cursor = 0usize;
		f.write_str("{\n")?;
		for op in self.ops.iter() {
			write!(f, "    {op:?}")?;
			if !op.has_arguments() {
				f.write_str(",\n")?;
				continue;
			}
			let arg = self.op_args[arg_cursor];
			write!(f, "({arg}),")?;
			match *op {
				OpCode::LoadConst => {
					let value = &self.const_pool[arg as usize];
					write!(f, " // {value:?}")?;
				}
				OpCode::RefSetProperty | OpCode::SetProperty | OpCode::GetProperty => {
					let value = SymbolId::new(arg.try_into().expect("Invalid symbol id"))
						.expect("Invalid symbol id");
					let name = &self.symbol_pool[value];
					write!(f, " // {name}")?;
				}
				_ => {}
			}

			arg_cursor += 1;
			f.write_str("\n")?;
		}
		f.write_str("}")
	}
}

impl Display for ByteCode<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		let mut max = 0;
		let line_num_len = format!("{}", self.ops.len()).len();
		let mut arg_cursor = 0usize;
		let mut lines = Vec::with_capacity(self.ops.len());
		for (index, op) in self.ops.iter().enumerate() {
			let op_text = format!("{op}");
			let mut line = String::new();
			write!(
				&mut line,
				"{index:>pad$} │ {op_text}",
				pad = line_num_len + 1
			)?;
			let mut instruction_len = op_text.len();
			if op.has_arguments() {
				let arg = self.op_args[arg_cursor];
				let arg_text = format!(" {arg}");
				line += &arg_text;
				instruction_len += arg_text.len();
				match *op {
					OpCode::LoadConst => {
						let value = &self.const_pool[arg as usize];
						let mut debug_value = String::new();
						value.lang_debug_fmt(&mut debug_value, &self.object_pool)?;
						let comment = format!(" // {debug_value}");
						instruction_len += comment.len();
						write!(&mut line, "{}", ansii_green(comment))?;
					}
					OpCode::RefSetProperty | OpCode::SetProperty | OpCode::GetProperty => {
						let value = SymbolId::new(arg.try_into().expect("Invalid symbol id"))
							.expect("Invalid symbol id");
						let name = &self.symbol_pool[value];
						let comment = format!(" //{name}");
						instruction_len += comment.len();
						write!(&mut line, "{}", ansii_green(comment))?;
					}
					_ => {}
				}
				arg_cursor += 1;
			}
			if instruction_len > max {
				max = instruction_len + 1;
			}
			lines.push(line);
		}
		let pipe = "─".repeat(max.max(11));
		writeln!(f, "────{pipe}")?;
		writeln!(f, "ByteCode output:")?;
		writeln!(f, "────{pipe}")?;
		writeln!(f, "local_count: {}", self.local_count)?;
		writeln!(f, "global_count: {}", self.global_count)?;
		let start_seperator = {
			let number_len = format!("{index:<pad$}|", pad = line_num_len + 1, index = 0).len();
			let start = "─".repeat(number_len);
			format!("{start}┬{pipe}")
		};
		writeln!(f, "{start_seperator}")?;
		if self.ops.is_empty() {
			return write!(f, "0 │ ");
		}

		for line in lines {
			writeln!(f, "{line}")?;
		}
		Ok(())
	}
}

fn ansii_green(value: impl ToString) -> String {
	let value = value.to_string();
	format!("\x1b[0;92m{value}\x1b[0m")
}
#[derive(Clone, Debug, Copy, PartialEq, Eq, Deserialize, Serialize, VariantName)]
#[repr(u8)]
pub enum OpCode {
	NoOp = 0,
	LoadConst,
	SwapWith,
	LoadLocal,
	StoreLocal,
	LoadGlobal,
	StoreGlobal,
	SetNull,
	Pop,
	Goto,
	Branch,
	NotBranch,
	Add,
	Mult,
	Div,
	Sub,
	Mod,
	And,
	Or,
	Greater,
	Lesser,
	GreaterEq,
	LesserEq,
	NotEq,
	Eq,
	/// Null coalescing binary instruction
	NullCo,
	Not,
	Neg,
	/// Halts program execution
	Exit,
	Ret,

	/// Pops a function out of the current stack, their arguments, then calling it
	CallN,
	Call,
	Call1,
	Call2,
	Call3,
	Call4,
	Flush,
	FlushNull,
	Index,
	IndexMut,
	MakeList,
	#[name = "setprop"]
	SetProperty,
	#[name = "refsetprop"]
	RefSetProperty,
	#[name = "getprop"]
	GetProperty,
	NewInstance,
	CallMethodN,
	CallMethod,
	CallMethod1,
	CallMethod2,
	CallMethod3,
	CallMethod4,
}
impl OpCode {
	pub fn has_arguments(&self) -> bool {
		matches!(
			self,
			Self::LoadConst
				| Self::SwapWith
				| Self::LoadLocal
				| Self::StoreLocal
				| Self::LoadGlobal
				| Self::StoreGlobal
				| Self::Goto
				| Self::Branch
				| Self::NotBranch
				| Self::CallN
				| Self::MakeList
				| Self::SetProperty
				| Self::RefSetProperty
				| Self::GetProperty
				| Self::CallMethodN
		)
	}
}
impl Display for OpCode {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			OpCode::SetProperty | OpCode::GetProperty | OpCode::RefSetProperty => {
				write!(f, "{}", self.variant_name())
			}
			others => {
				let mut string_repr = format!("{others:?}");
				string_repr.make_ascii_lowercase();
				string_repr = string_repr.replace('(', " ");
				string_repr = string_repr.replace(")", "");
				write!(f, "{}", string_repr)
			}
		}
	}
}

pub struct CallMethodArgs {
	pub id: SymbolId,
	pub arity: u8,
}
impl From<CallMethodArgs> for u64 {
	fn from(value: CallMethodArgs) -> Self {
		let out = value.id.0.get() as u64;
		value.arity as u64 | out << 8
	}
}
impl From<u64> for CallMethodArgs {
	fn from(value: u64) -> Self {
		let id = unsafe { SymbolId::new_unchecked((value >> 8) as u32) };
		let mask = u64::MAX << 8;
		let arity = (value & !mask) as u8;
		CallMethodArgs { id, arity }
	}
}
