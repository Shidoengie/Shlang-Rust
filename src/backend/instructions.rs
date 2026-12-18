use crate::{
	backend::vm::values::*,
	collections::{FileId, SpanMap},
	symbols::{SymbolArray, SymbolId},
	utils::compact_iter_debug,
};

use crate::collections::NonMaxU32;
use serde::{Deserialize, Deserializer, Serialize, Serializer, de::Error};
use std::fmt::{Debug, Display, Write};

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
		if self.ops.is_empty() {
			write!(f, "0 | ")?;
			return Ok(());
		}
		for (index, op) in self.ops.iter().enumerate() {
			writeln!(f, "{index:<2} | {op}")?;
		}
		Ok(())
	}
}
#[derive(Clone, Debug, Copy, PartialEq, Eq, Deserialize, Serialize)]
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
	SetProperty,
	RefSetProperty,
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
		let mut string_repr = format!("{self:?}");
		string_repr.make_ascii_lowercase();
		string_repr = string_repr.replace('(', " ");
		string_repr = string_repr.replace(")", "");
		write!(f, "{}", string_repr)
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
