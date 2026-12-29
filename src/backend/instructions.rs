use crate::{
	backend::{bytes::ByteRepr, vm::values::*},
	collections::{FileId, SpanMap},
	size_of,
	symbols::{SymbolArray, SymbolId},
};

use serde::{Deserialize, Serialize};
use std::{
	fmt::{Debug, Display, Write},
	io,
};
use strum::{AsRefStr, FromRepr};

#[derive(Deserialize, Serialize, PartialEq, Eq, Clone, Debug, Copy, AsRefStr, FromRepr)]
#[repr(u8)]
pub enum OpCode {
	NoOp = 0,
	LoadConst,   //usize
	SwapWith,    //usize
	LoadLocal,   //usize
	StoreLocal,  //usize
	LoadGlobal,  //usize
	StoreGlobal, //usize
	SetNull,
	Pop,
	Goto,      //usize
	Branch,    //usize
	NotBranch, //usize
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
	#[strum(serialize = "setprop")]
	SetProperty, //u32
	#[strum(serialize = "refsetprop")]
	RefSetProperty, //u32
	#[strum(serialize = "getprop")]
	GetProperty, //u32
	NewInstance,
	CallMethodN, //usize
	CallMethod,
	CallMethod1,
	CallMethod2,
	CallMethod3,
	CallMethod4,
}

impl OpCode {
	pub const fn argument_size(&self) -> usize {
		match self {
			Self::LoadConst
			| Self::SwapWith
			| Self::LoadLocal
			| Self::StoreLocal
			| Self::LoadGlobal
			| Self::StoreGlobal
			| Self::Goto
			| Self::Branch
			| Self::NotBranch
			| Self::MakeList => size_of!(usize),
			Self::CallMethodN => CallMethodArgs::BYTE_WIDTH,
			Self::CallMethod
			| Self::CallMethod1
			| Self::CallMethod2
			| Self::CallMethod3
			| Self::CallMethod4 => size_of!(SymbolId),
			Self::GetProperty | Self::SetProperty | Self::RefSetProperty => size_of!(SymbolId),
			Self::CallN => size_of!(u8),
			_ => 0usize,
		}
	}
	pub const fn has_arguments(&self) -> bool {
		self.argument_size() > 0
	}

	fn fmt_debug_arg(&self, buffer: &[u8], offset: usize) -> String {
		match self {
			Self::LoadConst
			| Self::SwapWith
			| Self::LoadLocal
			| Self::StoreLocal
			| Self::LoadGlobal
			| Self::StoreGlobal
			| Self::Goto
			| Self::Branch
			| Self::NotBranch
			| Self::MakeList => {
				let arg = usize::read_bytes_at(buffer, offset + 1).unwrap();
				format!("{arg:?}")
			}
			Self::GetProperty | Self::SetProperty | Self::RefSetProperty => {
				let arg = SymbolId::read_bytes_at(buffer, offset + 1).unwrap();
				format!("{arg}")
			}
			Self::CallMethod
			| Self::CallMethod1
			| Self::CallMethod2
			| Self::CallMethod3
			| Self::CallMethod4 => {
				let arg = SymbolId::read_bytes_at(buffer, offset + 1).unwrap();
				format!("{arg}")
			}
			Self::CallMethodN => {
				let arg = CallMethodArgs::read_bytes_at(buffer, offset + 1).unwrap();
				format!("{}, {}", arg.id, arg.arity)
			}
			Self::CallN => {
				let arg = u8::read_bytes_at(buffer, offset + 1).unwrap();
				format!("{arg:?}")
			}
			_ => String::new(),
		}
	}
}

impl Display for OpCode {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			OpCode::SetProperty | OpCode::GetProperty | OpCode::RefSetProperty => {
				write!(f, "{}", self.as_ref())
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
impl ByteRepr for CallMethodArgs {
	const BYTE_WIDTH: usize = size_of!(SymbolId) + size_of!(u8);
	fn write_bytes(&self, buffer: &mut Vec<u8>) {
		self.id.write_bytes(buffer);
		buffer.push(self.arity);
	}
	fn read_bytes_at(buffer: &[u8], offset: usize) -> io::Result<Self>
	where
		Self: Sized,
	{
		let end = offset
			.checked_add(Self::BYTE_WIDTH)
			.ok_or_else(|| io::Error::from(io::ErrorKind::InvalidInput))?;
		if buffer.len() < end {
			return Err(io::ErrorKind::UnexpectedEof.into());
		}
		let id = SymbolId::read_bytes_at(buffer, offset)?;
		let arity = u8::read_bytes_at(buffer, offset + size_of!(SymbolId))?;
		Ok(Self { id, arity })
	}
}

#[derive(Deserialize, Serialize)]
#[serde(bound(deserialize = "'de: 'a"))]
pub struct ByteCode<'a> {
	pub file_id: FileId,
	pub ops: Box<[u8]>,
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
			.field("span_map", &self.span_map)
			.field("global_count", &self.global_count)
			.field("local_count", &self.local_count)
			.field("globals", &self.globals)
			.field("const_pool", &self.const_pool)
			.field("symbol_pool", &self.symbol_pool)
			.field("object_pool", &self.object_pool)
			.finish()?;
		write!(f, " = ")?;
		let mut op_cursor = 0usize;
		f.write_str("{\n")?;

		while let Some(op) = self.ops.get(op_cursor) {
			let op = OpCode::from_repr(*op).unwrap();
			write!(f, "    {op:?}")?;
			if !op.has_arguments() {
				f.write_str(",\n")?;
				op_cursor += 1;
				continue;
			}

			let arg = op.fmt_debug_arg(&self.ops, op_cursor);
			write!(f, "({arg}),")?;
			match op {
				OpCode::LoadConst => {
					let arg = usize::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
					let value = &self.const_pool[arg];
					write!(f, " // {value:?}")?;
				}
				OpCode::RefSetProperty | OpCode::SetProperty | OpCode::GetProperty => {
					let value = SymbolId::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
					let name = &self.symbol_pool[value];
					write!(f, " // {name}")?;
				}
				OpCode::CallMethod
				| OpCode::CallMethod1
				| OpCode::CallMethod2
				| OpCode::CallMethod3
				| OpCode::CallMethod4 => {
					let value = SymbolId::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
					let name = &self.symbol_pool[value];
					write!(f, " // {name}")?;
				}
				OpCode::CallMethodN => {
					let args = CallMethodArgs::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
					let name = &self.symbol_pool[args.id];
					write!(f, " // {name}, arity {}", args.arity)?;
				}
				_ => {}
			}

			op_cursor += 1 + op.argument_size();
			f.write_str("\n")?;
		}
		f.write_str("}")
	}
}

impl Display for ByteCode<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		let mut max = 0;

		let line_num_len = format!("{}", self.ops.len()).len();
		let mut lines = Vec::with_capacity(self.ops.len());
		let mut op_cursor = 0usize;
		while let Some(op) = self.ops.get(op_cursor) {
			let op = OpCode::from_repr(*op).unwrap();
			let op_text = format!("{op}");
			let mut line = String::new();
			write!(
				&mut line,
				"{op_cursor:>pad$} │ {op_text}",
				pad = line_num_len + 1
			)?;
			let mut instruction_len = op_text.len();
			if op.has_arguments() {
				let arg_text = format!(" {}", op.fmt_debug_arg(&self.ops, op_cursor));
				line += &arg_text;
				instruction_len += arg_text.len();
				match op {
					OpCode::LoadConst => {
						let arg = usize::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
						let value = &self.const_pool[arg];
						let mut debug_value = String::new();
						value.lang_debug_fmt(&mut debug_value, &self.object_pool)?;
						let comment = format!(" // {debug_value}");
						instruction_len += comment.len();
						write!(&mut line, "{}", ansii_green(comment))?;
					}
					OpCode::RefSetProperty | OpCode::SetProperty | OpCode::GetProperty => {
						let value = SymbolId::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
						let name = &self.symbol_pool[value];
						let comment = format!(" //{name}");
						instruction_len += comment.len();
						write!(&mut line, "{}", ansii_green(comment))?;
					}
					OpCode::CallMethod
					| OpCode::CallMethod1
					| OpCode::CallMethod2
					| OpCode::CallMethod3
					| OpCode::CallMethod4 => {
						let value = SymbolId::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
						let name = &self.symbol_pool[value];
						let comment = format!(" //{name}");
						instruction_len += comment.len();
						write!(&mut line, "{}", ansii_green(comment))?;
					}
					OpCode::CallMethodN => {
						let args = CallMethodArgs::read_bytes_at(&self.ops, op_cursor + 1).unwrap();
						let name = &self.symbol_pool[args.id];
						let comment = format!(" //{name}, arity {}", args.arity);
						instruction_len += comment.len();
						write!(&mut line, "{}", ansii_green(comment))?;
					}
					_ => {}
				}
			}
			if instruction_len > max {
				max = instruction_len + 1;
			}
			lines.push(line);
			op_cursor += 1 + op.argument_size();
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
