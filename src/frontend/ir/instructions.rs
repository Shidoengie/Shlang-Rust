use core::fmt;
use std::{
	collections::HashMap,
	fmt::{Debug, Display},
};

use crate::symbols::{FieldKey, SymbolArray, SymbolId};
use crate::{
	collections::{NonMaxU32, Spanned, sorted_debug_map},
	utils::compact_iter_debug,
};
use serde::{Deserialize, Serialize};
use strum::AsRefStr;

#[derive(Clone, Default, Deserialize, Serialize, AsRefStr)]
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
impl Debug for IrNode {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Self::NoOp => write!(f, "NoOp"),
			Self::Label(arg0) => write!(f, "Label({arg0})"),
			Self::Push(arg0) => write!(f, "Push({arg0:?})"),
			Self::LoadLocal(arg0) => write!(f, "LoadLocal({arg0})"),
			Self::StoreLocal(arg0) => write!(f, "StoreLocal({arg0})"),
			Self::LoadGlobal(arg0) => write!(f, "LoadGlobal({arg0})"),
			Self::StoreGlobal(arg0) => write!(f, "StoreGlobal({arg0})"),
			Self::Pop => write!(f, "Pop"),
			Self::Goto(arg0) => write!(f, "Goto({arg0})"),
			Self::Branch(arg0) => write!(f, "Branch({arg0})"),
			Self::NotBranch(arg0) => write!(f, "NotBranch({arg0})"),
			Self::Add => write!(f, "Add"),
			Self::Mult => write!(f, "Mult"),
			Self::Div => write!(f, "Div"),
			Self::Sub => write!(f, "Sub"),
			Self::Mod => write!(f, "Mod"),
			Self::And => write!(f, "And"),
			Self::Or => write!(f, "Or"),
			Self::Greater => write!(f, "Greater"),
			Self::Lesser => write!(f, "Lesser"),
			Self::GreaterEq => write!(f, "GreaterEq"),
			Self::LesserEq => write!(f, "LesserEq"),
			Self::NotEq => write!(f, "NotEq"),
			Self::Eq => write!(f, "Eq"),
			Self::NullCo => write!(f, "NullCo"),
			Self::Not => write!(f, "Not"),
			Self::Neg => write!(f, "Neg"),
			Self::Stop => write!(f, "Stop"),
			Self::Ret => write!(f, "Ret"),
			Self::SetNull => write!(f, "SetNull"),
			Self::SwapWith(arg0) => write!(f, "SwapWith({arg0})"),
			Self::Call(arg0) => write!(f, "Call({arg0})"),
			Self::Flush => write!(f, "Flush"),
			Self::FlushNull => write!(f, "FlushNull"),
			Self::Index => write!(f, "Index"),
			Self::IndexMut => write!(f, "IndexMut"),
			Self::MakeList(arg0) => write!(f, "MakeList({arg0})"),
			Self::GetProperty(arg0) => write!(f, "GetProperty({arg0})"),
			Self::SetProperty(arg0) => write!(f, "SetProperty({arg0})"),
			Self::RefSetProperty(arg0) => write!(f, "RefSetProperty({arg0})"),
			Self::NewInstance => write!(f, "NewInstance"),
			Self::CallMethod(arg0, arg1) => write!(f, "CallMethod({arg0}, {arg1})"),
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
			Self::Int(arg0) => write!(f, "Int({arg0})"),
			Self::Float(arg0) => write!(f, "Float({arg0})"),
			Self::Bool(arg0) => write!(f, "Bool({arg0})"),
			Self::String(arg0) => write!(f, "String({arg0:#?})"),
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
	pub ops: Vec<Spanned<IrNode>>,
	pub globals: Vec<IrLiteral>,
	pub global_count: usize,
	pub local_count: u16,
	pub symbol_pool: SymbolArray<'a>,
}
impl Debug for Ir<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.debug_struct("Ir")
			.field("file_id", &self.file_id)
			.field("global_count", &self.global_count)
			.field("local_count", &self.local_count)
			.field("symbol_pool", &self.symbol_pool)
			.field("globals", &self.globals)
			.finish()?;
		write!(f, " = ")?;

		let iter = self.ops.iter();
		writeln!(f, "[")?;
		for op in iter {
			if let IrNode::Label(_) = &op.item {
				writeln!(f, "  {op:?},")?;
				continue;
			}
			writeln!(f, "    {op:?},")?;
		}
		write!(f, "]")?;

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
			match op.item {
				IrNode::GetProperty(prop) | IrNode::SetProperty(prop) => {
					let name = &self.symbol_pool[prop];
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
	format!("\x1b[0;92m{value}\x1b[0m")
}
