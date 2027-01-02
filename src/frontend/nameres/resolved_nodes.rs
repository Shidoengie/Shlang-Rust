use std::{collections::HashMap, fmt::Debug};

use serde::{Deserialize, Serialize};

use crate::{
	collections::{
		FileId, sorted_debug_map,
		spans::{Span, Spanned},
	},
	frontend::nameres::scope::VarId,
	frontend::opkind::*,
	symbols::{FieldKey, Symbol, SymbolArray, SymbolId},
};

type NodeRefSpan = Spanned<Box<ResolvedNode>>;

#[derive(Clone, Deserialize, Serialize)]
pub enum ResolvedNode {
	BinaryNode(Box<BinaryNode>),
	UnaryNode(UnaryOp, NodeRefSpan),
	Result(NodeRefSpan),
	Return(NodeRefSpan),
	Break,
	Continue,
	Assignment {
		target: NodeRefSpan,
		value: NodeRefSpan,
	},
	Variable {
		id: VarId,
	},
	Decl(Decl),
	Index {
		target: NodeRefSpan,
		index: NodeRefSpan,
	},
	Call {
		callee: NodeRefSpan,
		args: Vec<Spanned<ResolvedNode>>,
	},

	Branch(Branch),

	Loop(Block),
	While {
		condition: NodeRefSpan,
		block: Block,
	},
	Constructor {
		target: NodeRefSpan,
		params: HashMap<SymbolId, Spanned<ResolvedNode>>,
	},
	ForLoop {
		loop_var: u16,
		list: NodeRefSpan,
		block: Block,
	},
	DoBlock(Block),
	FieldAccess(NodeRefSpan, Spanned<AccessType>),

	Literal(Literal),
	ComplexLiteral(ComplexLiteral),
}

#[derive(Clone, Serialize, Deserialize)]
pub enum Literal {
	Null,
	Bool(bool),
	String(String),
	Float(f64),
	Int(i64),
	FunctionLit(FunctionLit),
}
#[derive(Clone, Serialize, Deserialize)]
pub enum ComplexLiteral {
	RecordLit(HashMap<SymbolId, NodeRefSpan>),
	ClassLit(ClassLit),
	ListLit(Vec<Spanned<ResolvedNode>>),
}

impl Debug for Literal {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Self::Bool(val) => {
				if *val {
					f.write_str("true")
				} else {
					f.write_str("false")
				}
			}
			Self::Int(num) => write!(f, "Int({num})"),
			Self::Float(num) => write!(f, "Float({num})"),
			Self::String(val) => write!(f, r#"String("{val}")"#),
			Self::FunctionLit(func) => Debug::fmt(func, f),
			Self::Null => f.write_str("Null"),
		}
	}
}
impl Debug for ComplexLiteral {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Self::RecordLit(map) => Debug::fmt(&sorted_debug_map(map), f),
			Self::ListLit(list) => {
				f.write_str("List")?;
				f.debug_list().entries(list).finish()
			}
			Self::ClassLit(class) => Debug::fmt(class, f),
		}
	}
}
pub trait IntoRNodespan {
	fn to_rnodespan(self, span: Span) -> RNodeSpan;
}

macro_rules! rnodes_from {
    ($($name:ident)*) => {
        $(
            impl ::core::convert::From<$name> for ResolvedNode {
                fn from(node: $name) -> Self {
                    Self::$name(node)
                }
            }
            impl IntoRNodespan for $name {
                fn to_rnodespan(self,span:Span) -> RNodeSpan {
                    Spanned::new(ResolvedNode::$name(self),span)
                }

            }
        )*
    }
}
rnodes_from! { Decl Branch }
macro_rules! literals_from {
    ($($name:ident)*) => {
        $(
            impl ::core::convert::From<$name> for ResolvedNode {
                fn from(node: $name) -> Self {
                    Self::Literal(Literal::$name(node))
                }
            }
            impl IntoRNodespan for $name {
                fn to_rnodespan(self,span:Span) -> RNodeSpan {
                    Spanned::new(ResolvedNode::Literal(Literal::$name(self)),span)
                }

            }
        )*
    }
}
macro_rules! complex_literals_from {
    ($($name:ident)*) => {
        $(
            impl ::core::convert::From<$name> for ResolvedNode {
                fn from(node: $name) -> Self {
                    Self::ComplexLiteral(ComplexLiteral::$name(node))
                }
            }
            impl IntoRNodespan for $name {
                fn to_rnodespan(self, span: Span) -> RNodeSpan {
                    Spanned::new(
                        ResolvedNode::ComplexLiteral(ComplexLiteral::$name(self)),
                        span,
                    )
                }
            }
        )*
    }
}
literals_from!(FunctionLit);
complex_literals_from!(ClassLit);
#[derive(Debug, Deserialize, Serialize)]
#[serde(bound(deserialize = "'de: 'a"))]
pub struct ResolvedAstNode<'a> {
	pub node: RNodeSpan,
	pub global_count: u32,
	pub local_count: u16,
	pub symbol_pool: SymbolArray<'a>,
	pub file_id: FileId,
}
impl<'a> ResolvedAstNode<'a> {
	pub fn new(
		node: RNodeSpan,
		global_count: u32,
		local_count: u16,
		symbol_pool: SymbolArray<'a>,
		file_id: FileId,
	) -> Self {
		Self {
			node,
			global_count,
			local_count,
			symbol_pool,
			file_id,
		}
	}
}
#[derive(Debug, Deserialize, Serialize)]
#[serde(bound(deserialize = "'de: 'a"))]
pub struct ResolvedAst<'a> {
	pub proc: Vec<RNodeSpan>,
	pub proc_span: Span,
	pub global_count: u32,
	pub local_count: u16,
	pub symbol_pool: SymbolArray<'a>,
	pub file_id: FileId,
}

pub type RNodeSpan = Spanned<ResolvedNode>;

impl Debug for ResolvedNode {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Self::Variable { id } => write!(f, "Variable({id:?})"),
			Self::Literal(lit) => Debug::fmt(lit, f),
			Self::ComplexLiteral(lit) => Debug::fmt(lit, f),
			Self::Break => f.write_str("Break"),
			Self::Continue => f.write_str("Continue"),
			Self::Decl(decl) => Debug::fmt(decl, f),
			Self::Index { target, index } => f
				.debug_struct("Index")
				.field("target", target)
				.field("index", index)
				.finish(),
			Self::DoBlock(block) => {
				write!(f, "Do ")?;
				f.debug_set().entries(&block.item).finish()
			}
			Self::Loop(block) => {
				write!(f, "Loop ")?;
				f.debug_set().entries(&block.item).finish()
			}

			Self::Return(ret) => f.debug_tuple("Return").field(&ret.item).finish(),
			Self::Result(ret) => f.debug_tuple("Result").field(&ret.item).finish(),
			Self::BinaryNode(node) => Debug::fmt(node, f),
			Self::UnaryNode(op, node) => f.debug_tuple("Unary").field(op).field(node).finish(),
			Self::Constructor { target, params } => f
				.debug_struct("Constructor")
				.field("target", target)
				.field("params", &sorted_debug_map(params))
				.finish(),
			Self::Branch(branch) => write!(f, "{:?}", branch),
			Self::ForLoop {
				loop_var,
				list,
				block,
			} => f
				.debug_struct("ForLoop")
				.field("loop_var", loop_var)
				.field("list", list)
				.field("block", block)
				.finish(),
			Self::Assignment { target, value } => write!(f, "Assign({target:#?} = {value:#?})"),
			Self::FieldAccess(target, access) => f
				.debug_tuple("FieldAccess")
				.field(target)
				.field(access)
				.finish(),
			Self::While { condition, block } => f
				.debug_struct("While")
				.field("condition", condition)
				.field("block", block)
				.finish(),
			Self::Call { callee, args } => f
				.debug_struct("Call")
				.field("callee", callee)
				.field("args", args)
				.finish(),
		}
	}
}

pub type Block = Spanned<Vec<RNodeSpan>>;
#[derive(Clone, Deserialize, Serialize, Debug)]
pub struct BinaryNode {
	pub kind: BinaryOp,
	pub operator_span: Span,
	pub left: RNodeSpan,
	pub right: RNodeSpan,
}
impl From<BinaryNode> for ResolvedNode {
	fn from(node: BinaryNode) -> Self {
		Self::BinaryNode(Box::new(node))
	}
}
impl IntoRNodespan for BinaryNode {
	fn to_rnodespan(self, span: Span) -> RNodeSpan {
		Spanned::new(ResolvedNode::BinaryNode(Box::new(self)), span)
	}
}
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Branch {
	pub condition: NodeRefSpan,
	pub if_block: Block,
	pub else_block: Option<Block>,
}
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Decl {
	pub id: VarId,
	pub expr: NodeRefSpan,
}

#[derive(Clone, Deserialize, Serialize)]
pub struct FunctionLit {
	pub args: Vec<u16>,
	pub block: Block,
	pub local_count: u16,
}
impl Debug for FunctionLit {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		write!(f, "Function(")?;
		for (index, id) in self.args.iter().enumerate() {
			write!(f, "{id}")?;
			if index + 1 != self.args.len() {
				write!(f, ", ")?;
			}
		}
		write!(f, ")")?;
		f.debug_set().entries(&self.block.item).finish()
	}
}
#[derive(Clone, Debug, Deserialize, Serialize)]
pub enum AccessType {
	Property(SymbolId),
	Method(MethodAccess),
}
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct MethodAccess {
	pub callee: SymbolId,
	pub callee_span: Span,
	pub args: Vec<RNodeSpan>,
	pub arg_span: Span,
}
#[derive(Clone, Default, Deserialize, Serialize)]
pub struct ClassLit {
	pub id: VarId,
	pub name: Option<Symbol>,
	#[serde(with = "crate::symbols::field_key_map")]
	pub fields: HashMap<FieldKey, Spanned<Field>>,
	#[serde(with = "crate::symbols::field_key_map")]
	pub methods: HashMap<FieldKey, Spanned<Method>>,
}

impl Debug for ClassLit {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.debug_struct("ClassLit")
			.field("id", &self.id)
			.field("name", &self.name)
			.field("fields", &sorted_debug_map(&self.fields))
			.field("methods", &sorted_debug_map(&self.methods))
			.finish()
	}
}
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Field {
	pub default: Option<RNodeSpan>,
	pub readonly: bool,
	pub name_span: Span,
	pub modifier_span: Span,
	pub private: bool,
}
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Method {
	pub block: Block,
	pub args: Vec<u16>,
	pub local_count: u16,
	pub name_span: Span,
	pub modifier_span: Span,
	pub private: bool,
}

#[cfg(test)]
mod serde_tests {
	use super::*;
	use crate::symbols::SymbolSet;

	#[test]
	fn resolved_ast_round_trips_as_json() {
		let span = Span::new(0, 0);
		let mut symbols = SymbolSet::new();
		let field_id = symbols.push("field");
		let mut fields = HashMap::new();
		fields.insert(
			FieldKey::new(field_id, false),
			Spanned::new(
				Field {
					default: None,
					readonly: false,
					name_span: span,
					modifier_span: span,
					private: false,
				},
				span,
			),
		);
		let ast = ResolvedAst {
			proc: vec![
				ClassLit {
					id: VarId::Local(0),
					name: None,
					fields,
					methods: HashMap::new(),
				}
				.to_rnodespan(span),
			],
			proc_span: Span::new(0, 1),
			global_count: 0,
			local_count: 0,
			symbol_pool: symbols.into_packed(),
			file_id: FileId::ANON,
		};

		let json = serde_json::to_string(&ast).unwrap();
		let decoded: ResolvedAst<'_> = serde_json::from_str(&json).unwrap();
		assert_eq!(decoded.proc.len(), 1);
		assert!(matches!(
			&decoded.proc[0].item,
			ResolvedNode::ComplexLiteral(ComplexLiteral::ClassLit(class)) if class.fields.len() == 1
		));
		assert!(decoded.file_id.is_anonymous());
	}
}
