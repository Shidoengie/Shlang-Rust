use crate::{
	backend::{bytes::ByteRepr, vm::values::*},
	collections::{FileId, SpanMap},
	size_of,
	symbols::{SymbolArray, SymbolId},
};
use serde::{Deserialize, Serialize};
use std::{
	fmt::{self, Debug, Display, Write},
	io,
};
use strum::{AsRefStr, FromRepr};

#[derive(Deserialize, Serialize, PartialEq, Eq, Clone, Debug, Copy, AsRefStr, FromRepr)]
#[repr(u8)]
pub enum OpCode {
	NoOp = 0,
	LoadConst,   //usize
	SwapWith,    //usize
	LoadLocal,   //u16
	StoreLocal,  //u16
	LoadGlobal,  //u32
	StoreGlobal, //u32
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
	Call, //u8
	Call0,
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
	CallMethod,  //Symbolid + u8
	CallMethod0, // Symbolid
	CallMethod1, // Symbolid
	CallMethod2, // Symbolid
	CallMethod3, // Symbolid
	CallMethod4, // Symbolid
}

impl OpCode {
	pub const fn argument_size(&self) -> usize {
		match self {
			Self::LoadConst
			| Self::SwapWith
			| Self::Goto
			| Self::Branch
			| Self::NotBranch
			| Self::MakeList => size_of!(u64),
			Self::LoadLocal | Self::StoreLocal => size_of!(u16),
			Self::LoadGlobal | Self::StoreGlobal => size_of!(u32),
			Self::CallMethod => CallMethodArgs::BYTE_WIDTH,
			Self::CallMethod0
			| Self::CallMethod1
			| Self::CallMethod2
			| Self::CallMethod3
			| Self::CallMethod4 => size_of!(SymbolId),
			Self::GetProperty | Self::SetProperty | Self::RefSetProperty => size_of!(SymbolId),
			Self::Call => size_of!(u8),
			_ => 0usize,
		}
	}
	pub const fn instruction_size(&self) -> usize {
		1 + self.argument_size()
	}
	pub const fn has_arguments(&self) -> bool {
		self.argument_size() > 0
	}

	fn fmt_debug_arg(&self, buffer: &[u8], offset: usize) -> String {
		match self {
			Self::LoadConst
			| Self::SwapWith
			| Self::Goto
			| Self::Branch
			| Self::NotBranch
			| Self::MakeList => {
				let arg = usize::read_bytes_at(buffer, offset).unwrap();
				format!("{arg:?}")
			}
			Self::LoadLocal | Self::StoreLocal => {
				u16::read_bytes_at(buffer, offset).unwrap().to_string()
			}

			Self::LoadGlobal | Self::StoreGlobal => {
				u32::read_bytes_at(buffer, offset).unwrap().to_string()
			}
			Self::GetProperty | Self::SetProperty | Self::RefSetProperty => {
				let arg = SymbolId::read_bytes_at(buffer, offset).unwrap();
				format!("{arg}")
			}
			Self::CallMethod0
			| Self::CallMethod1
			| Self::CallMethod2
			| Self::CallMethod3
			| Self::CallMethod4 => {
				let arg = SymbolId::read_bytes_at(buffer, offset).unwrap();
				format!("{arg}")
			}
			Self::CallMethod => {
				let arg = CallMethodArgs::read_bytes_at(buffer, offset).unwrap();
				format!("{}, {}", arg.id, arg.arity)
			}
			Self::Call => {
				let arg = u8::read_bytes_at(buffer, offset).unwrap();
				format!("{arg:?}")
			}
			_ => String::new(),
		}
	}
}

impl Display for OpCode {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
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
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		ByteCodePrinter::new(self, true).fmt(f)
	}
}

impl Display for ByteCode<'_> {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		ByteCodePrinter::new(self, false).fmt(f)
	}
}

pub struct ByteCodePrinter<'a> {
	bytecode: &'a ByteCode<'a>,
	cursor: usize,
	max_op_len: usize,
	num_padding: usize,
	is_debug: bool,
}
impl<'a> ByteCodePrinter<'a> {
	pub fn new(bytecode: &'a ByteCode<'a>, is_debug: bool) -> Self {
		Self {
			bytecode,
			cursor: 0,
			max_op_len: 11,
			is_debug,
			num_padding: bytecode.ops.len().to_string().len() + 1,
		}
	}
	fn fmt_arg_meaning(&self, op: OpCode) -> String {
		match op {
			OpCode::LoadConst if self.is_debug => {
				let arg = usize::read_bytes_at(&self.bytecode.ops, self.cursor).unwrap();
				let value = &self.bytecode.const_pool[arg];
				return format!("{value:?}");
			}
			OpCode::LoadConst => {
				let arg = usize::read_bytes_at(&self.bytecode.ops, self.cursor).unwrap();
				let value = &self.bytecode.const_pool[arg];
				let mut debug_value = String::new();
				value
					.lang_debug_fmt(&mut debug_value, &self.bytecode.object_pool)
					.expect("failed to write");
				return debug_value;
			}

			OpCode::RefSetProperty | OpCode::SetProperty | OpCode::GetProperty => {
				let value = SymbolId::read_bytes_at(&self.bytecode.ops, self.cursor).unwrap();
				let name = &self.bytecode.symbol_pool[value];
				return name.to_owned();
			}
			OpCode::CallMethod0
			| OpCode::CallMethod1
			| OpCode::CallMethod2
			| OpCode::CallMethod3
			| OpCode::CallMethod4 => {
				let value = SymbolId::read_bytes_at(&self.bytecode.ops, self.cursor).unwrap();
				let name = &self.bytecode.symbol_pool[value];
				return name.to_owned();
			}
			OpCode::CallMethod => {
				let args = CallMethodArgs::read_bytes_at(&self.bytecode.ops, self.cursor).unwrap();
				let name = &self.bytecode.symbol_pool[args.id];
				return format!("{name}, arity {}", args.arity);
			}
			_ => String::new(),
		}
	}
	fn fmt_op(&mut self, op: OpCode) -> String {
		if !op.has_arguments() {
			if self.is_debug {
				return format!("{op:?},");
			} else {
				return format!("{op},");
			}
		}
		let raw_arg = op.fmt_debug_arg(&self.bytecode.ops, self.cursor);
		let arg_meaning = self.fmt_arg_meaning(op);
		let arg_meaning = if arg_meaning.is_empty() {
			arg_meaning
		} else if self.is_debug {
			format!(" // {arg_meaning}")
		} else {
			ansii_green(format!(" // {arg_meaning}"))
		};
		if self.is_debug {
			return format!("{op:?}({raw_arg}),{arg_meaning}");
		}
		format!("{op} {raw_arg}{arg_meaning}",)
	}
	pub fn fmt_debug(&mut self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_struct("ByteCode")
			.field("file_id", &self.bytecode.file_id)
			.field("span_map", &self.bytecode.span_map)
			.field("global_count", &self.bytecode.global_count)
			.field("local_count", &self.bytecode.local_count)
			.field("globals", &self.bytecode.globals)
			.field("const_pool", &self.bytecode.const_pool)
			.field("symbol_pool", &self.bytecode.symbol_pool)
			.field("object_pool", &self.bytecode.object_pool)
			.finish()?;
		write!(f, " = ")?;
		f.write_str("{\n")?;
		while let Some(op) = self.bytecode.ops.get(self.cursor) {
			let op = OpCode::from_repr(*op).unwrap();
			self.cursor += 1;
			write!(
				f,
				"    {cursor}: {op}",
				op = self.fmt_op(op),
				cursor = self.cursor - 1
			)?;
			f.write_str("\n")?;
			self.cursor += op.argument_size();
		}

		f.write_str("}")?;
		Ok(())
	}
	pub fn fmt(mut self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		if self.is_debug {
			return self.fmt_debug(f);
		}
		let mut lines = String::new();
		while let Some(op) = self.bytecode.ops.get(self.cursor) {
			let op = OpCode::from_repr(*op).unwrap();
			self.cursor += 1;
			let op_text = self.fmt_op(op);
			lines += &format!(
				"{op_cursor:>pad$} │ {op_text}\n",
				pad = self.num_padding,
				op_cursor = self.cursor
			);
			if op_text.len() > self.max_op_len {
				self.max_op_len = op_text.len() + 1;
			}
			self.cursor += op.argument_size();
		}
		let pipe = "─".repeat(self.max_op_len);
		writeln!(f, "────{pipe}")?;
		writeln!(f, "ByteCode output:")?;
		writeln!(f, "────{pipe}")?;
		writeln!(f, "local_count: {}", self.bytecode.local_count)?;
		writeln!(f, "global_count: {}", self.bytecode.global_count)?;
		let start_seperator = {
			let number_len = format!("{index:<pad$}|", pad = self.num_padding, index = 0).len();
			let start = "─".repeat(number_len);
			format!("{start}┬{pipe}")
		};
		writeln!(f, "{start_seperator}")?;
		if self.bytecode.ops.is_empty() {
			write!(f, "0 │ ")?;
		} else {
			f.write_str(&lines)?;
		}

		Ok(())
	}
}
fn ansii_green(value: impl Display) -> String {
	format!("\x1b[0;92m{value}\x1b[0m")
}
