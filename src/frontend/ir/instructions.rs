use core::fmt;
use std::{
	collections::HashMap,
	fmt::{Debug, Display},
	num::NonZeroU32,
};

use crate::{
	collections::SpanMap,
	symbols::{FieldKey, SymbolArray, SymbolId},
};
use crate::{
	collections::{NonMaxU32, Spanned, sorted_debug_map},
	utils::compact_iter_debug,
};
use serde::{Deserialize, Serialize};
use strum::AsRefStr;

#[derive(Clone, Debug, Default, Deserialize, Serialize, AsRefStr)]
#[repr(u8)]
pub enum IrNode {
	#[default]
	NoOp = 0,
	Label(String),
	Push(IrLiteral),
	LoadLocal(u16),
	StoreLocal(u16),
	LoadGlobal(u32),
	StoreGlobal(u32),
	Pop,
	Goto(String),
	Branch(String),
	NotBranch(String),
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
	Stop,
	Ret,
	SetNull,
	SwapWith(IrLiteral),
	/// Pops a function out of stack, and their arguments, then calling it
	Call(u8),
	Flush,
	FlushNull,
	Index,
	IndexMut,
	MakeList(usize),
	#[strum(serialize = "getprop")]
	GetProperty(SymbolId),
	#[strum(serialize = "setprop")]
	SetProperty(SymbolId),
	/// Sets a property without popping the class
	#[strum(serialize = "refsetprop")]
	RefSetProperty(SymbolId),

	NewInstance,
	CallMethod(u8, SymbolId),
}

impl Display for IrNode {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		match self {
			IrNode::Label(label) => write!(f, "{}:", label),
			IrNode::Push(lit) => write!(f, "push {}", lit),
			IrNode::SetNull => write!(f, "setnull"),
			IrNode::SwapWith(value) => write!(f, "swapwith {value}"),
			IrNode::SetProperty(id) | IrNode::GetProperty(id) | IrNode::RefSetProperty(id) => {
				write!(f, "{tag} {id}", tag = self.as_ref())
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
#[derive(Clone, Default, Deserialize, Serialize)]
#[repr(u8)]
pub enum IrLiteral {
	#[default]
	Null = 0,
	Int(i64),
	Float(f64),
	Bool(bool),
	String(String),
	Function(Function),
	Class(ClassLit),
}
impl Debug for IrLiteral {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		match self {
			Self::Null => write!(f, "Null"),
			Self::Int(arg0) => f.debug_tuple("Int").field(arg0).finish(),
			Self::Float(arg0) => f.debug_tuple("Float").field(arg0).finish(),
			Self::Bool(arg0) => f.debug_tuple("Bool").field(arg0).finish(),
			Self::String(arg0) => f.debug_tuple("String").field(arg0).finish(),
			Self::Function(arg0) => write!(f, "{arg0:#?}"),
			Self::Class(arg0) => write!(f, "{arg0:#?}"),
		}
	}
}
impl Display for IrLiteral {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		match self {
			Self::Bool(v) => write!(f, "{v}"),
			Self::Int(v) => write!(f, "{v}i"),
			Self::Float(v) => write!(f, "{v}f"),
			Self::String(v) => write!(f, "\"{v}\""),
			Self::Null => write!(f, "null"),
			Self::Function(v) => write!(f, "{v}"),
			Self::Class(v) => write!(f, "{v}"),
		}
	}
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct Function {
	pub address: String,
	pub local_count: u16,
	pub param_count: u8,
}
impl Display for Function {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		write!(f, "<function@{}>", self.address)
	}
}
impl From<Function> for IrLiteral {
	fn from(value: Function) -> Self {
		Self::Function(value)
	}
}
#[derive(Clone, Default, Deserialize, Serialize)]
pub struct ClassLit {
	pub type_id: NonMaxU32,
	pub name: Option<Spanned<SymbolId>>,
	#[serde(with = "crate::symbols::field_key_map")]
	pub fields: HashMap<FieldKey, Field>,
	#[serde(with = "crate::symbols::field_key_map")]
	pub methods: HashMap<FieldKey, Method>,
	pub ctor_address: String,
}
impl Display for ClassLit {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		if let Some(name) = self.name {
			write!(f, "<class@{name}>")
		} else {
			write!(f, "<class@anon>")
		}
	}
}
impl Debug for ClassLit {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_struct("ClassLit")
			.field("name", &self.name)
			.field("fields", &sorted_debug_map(&self.fields))
			.field("methods", &sorted_debug_map(&self.methods))
			.finish()
	}
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Field {
	pub readonly: bool,
	pub private: bool,
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct Method {
	pub address: String,
	pub local_count: u16,
	pub param_count: u8,
	pub private: bool,
}

#[derive(Deserialize, Serialize)]
#[serde(bound(deserialize = "'de: 'a"))]
pub struct Ir<'a> {
	pub file_id: crate::collections::FileId,
	pub ops: Vec<IrNode>,
	pub globals: Vec<IrLiteral>,
	pub span_map: SpanMap,
	pub global_count: usize,
	pub local_count: u16,
	pub symbol_pool: SymbolArray<'a>,
}
impl Debug for Ir<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.debug_struct("Ir")
			.field("file_id", &self.file_id)
			.field("span_map", &self.span_map)
			.field("global_count", &self.global_count)
			.field("local_count", &self.local_count)
			.field("symbol_pool", &self.symbol_pool)
			.field("globals", &self.globals)
			.finish()?;
		write!(f, " = ")?;
		compact_iter_debug(f, self.ops.iter())?;
		f.write_str("\n")
	}
}
impl Display for Ir<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		let mut out = String::new();
		let mut max = 0;
		let line_num_len = format!("{}", self.ops.len()).len();
		for (index, op) in self.ops.iter().enumerate() {
			let mut line = format!("{index:>pad$} │ {op}", pad = line_num_len + 1);
			match op {
				IrNode::GetProperty(prop) | IrNode::SetProperty(prop) => {
					let name = &self.symbol_pool[*prop];
					line += &ansii_green(format!(" //{name}"))
				}
				_ => {}
			}
			let len = format!("{op}").len();
			if len > max {
				max = len + 1;
			}
			out += &(line + "\n");
		}
		let pipe = "─".repeat(max.max(11));
		writeln!(f, "────{pipe}")?;
		writeln!(f, "Ir output:")?;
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
			write!(f, "0 │ ")?;
		}

		f.write_str(&out)?;
		Ok(())
	}
}
fn ansii_green(value: impl ToString) -> String {
	let value = value.to_string();
	return format!("\x1b[0;92m{value}\x1b[0m");
}
