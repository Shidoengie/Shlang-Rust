use core::fmt;
use std::{
	collections::HashMap,
	fmt::{Debug, Display},
	num::NonZeroU32,
};

use crate::collections::{NonMaxU32, Spanned, sorted_debug_map};
use crate::symbols::{FieldKey, SymbolId};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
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
	GetProperty(SymbolId),
	SetProperty(SymbolId),
	/// Sets a property without popping the class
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
			IrNode::SetProperty(id) => write!(f, "setprop {id}"),
			IrNode::GetProperty(id) => write!(f, "getprop {id}"),
			IrNode::RefSetProperty(id) => write!(f, "refsetprop {id}"),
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
