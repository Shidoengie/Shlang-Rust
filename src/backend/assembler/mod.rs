#[cfg(test)]
mod tests;

use super::bytes::ByteRepr;
use crate::backend::instructions::*;
use crate::backend::vm::values::*;
use crate::frontend::ir::instructions::{Ir, IrLiteral, IrNode};
use crate::collections::{SpanMap, Spanned};
use crate::hashmap;
use crate::size_of;
use std::collections::HashMap;
impl IrNode {
	pub const fn instruction_size(&self) -> usize {
		1 + self.argument_size()
	}
	pub const fn argument_size(&self) -> usize {
		use crate::symbols::SymbolId;
		match self {
			Self::Push(_)
			| Self::SwapWith(_)
			| Self::Goto(_)
			| Self::Branch(_)
			| Self::NotBranch(_)
			| Self::MakeList(_) => size_of!(usize),
			Self::LoadLocal(_) | Self::StoreLocal(_) => size_of!(u16),
			Self::LoadGlobal(_) | Self::StoreGlobal(_) => size_of!(u32),
			Self::CallMethod(n, _) => {
				if *n > 4 {
					size_of!(u32)
				} else {
					CallMethodArgs::BYTE_WIDTH
				}
			}
			Self::GetProperty(_) | Self::SetProperty(_) | Self::RefSetProperty(_) => {
				size_of!(SymbolId)
			}
			Self::Call(n) if *n > 4 => size_of!(u8),
			_ => 0usize,
		}
	}
}
pub struct Assembler {
	label_map: HashMap<String, usize>,
	ops: Vec<u8>,
	const_pool: Vec<Value>,
	object_pool: Vec<Object>,

}

impl Default for Assembler {
	fn default() -> Self {
		Self::new()
	}
}

impl Assembler {
	pub fn new() -> Self {
		Self {
			label_map: HashMap::new(),
			ops: vec![],
			const_pool: vec![],
			object_pool: vec![],
		}
	}
	pub fn assemble<'a>(ir: Ir<'a>) -> ByteCode<'a> {
		let mut assembler = Self {
			ops: Vec::with_capacity(ir.ops.len()),
			..Default::default()
		};

		assembler.assemble_proc(ir)
	}

	pub fn assemble_proc<'a>(&mut self, ir: Ir<'a>) -> ByteCode<'a> {
		let mut span_map = SpanMap::new();
		self.build_label_map(&ir.ops, &mut span_map);

		let globals = ir
			.globals
			.into_iter()
			.map(|lit| self.literal_to_value(lit))
			.collect();

		for spanned in ir.ops {
			if let IrNode::Label(_) = spanned.item {
				continue;
			}
			self.assemble_node(spanned.item);
		}
		ByteCode {
			file_id: ir.file_id,
			ops: std::mem::take(&mut self.ops).into_boxed_slice(),
			const_pool: std::mem::take(&mut self.const_pool).into_boxed_slice(),
			object_pool: std::mem::take(&mut self.object_pool).into_boxed_slice(),
			span_map,
			global_count: ir.global_count,
			local_count: ir.local_count,
			globals,
			symbol_pool: ir.symbol_pool,
		}
	}

	fn build_label_map(&mut self, ops: &[Spanned<IrNode>], span_map: &mut SpanMap) {
		let mut output_offset = 0;
		for spanned in ops {
			match &spanned.item {
				IrNode::Label(name) => {
					self.label_map.insert(name.clone(), output_offset);
				}
				node => {
					let stop = output_offset + node.instruction_size();
					span_map.push(output_offset, stop, spanned.span);
					output_offset += node.instruction_size();
				}
			}
		}
	}

	fn push_literal(&mut self, lit: IrLiteral) {
		let value = self.literal_to_value(lit);
		let idx = self.const_pool.len();
		self.const_pool.push(value);
		self.push_arg(idx);
	}

	fn push_opcode(&mut self, op: OpCode) {
		self.ops.push(op as u8);
	}
	fn push_arg(&mut self, arg: impl ByteRepr) {
		arg.write_bytes(&mut self.ops);
	}
	fn push_op(&mut self, op: OpCode, arg: impl ByteRepr) {
		self.push_opcode(op);
		self.push_arg(arg);
	}
	fn assemble_node(&mut self, node: IrNode) {
		let code = match node {
			IrNode::NoOp => OpCode::NoOp,
			IrNode::Label(_) => unreachable!("This function should always be called after  "),
			IrNode::Push(lit) => {
				self.push_opcode(OpCode::LoadConst);
				self.push_literal(lit);
				return;
			}
			IrNode::LoadLocal(idx) => {
				self.push_op(OpCode::LoadLocal, idx);
				return;
			}
			IrNode::StoreLocal(idx) => {
				self.push_op(OpCode::StoreLocal, idx);
				return;
			}
			IrNode::LoadGlobal(idx) => {
				self.push_op(OpCode::LoadGlobal, idx);
				return;
			}
			IrNode::StoreGlobal(idx) => {
				self.push_op(OpCode::StoreGlobal, idx);
				return;
			}
			IrNode::Pop => OpCode::Pop,
			IrNode::Goto(label) => {
				let address = self.get_label_address(&label);
				self.push_op(OpCode::Goto, address);
				return;
			}
			IrNode::Branch(label) => {
				let address = self.get_label_address(&label);
				self.push_op(OpCode::Branch, address);
				return;
			}
			IrNode::NotBranch(label) => {
				let address = self.get_label_address(&label);
				self.push_op(OpCode::NotBranch, address);
				return;
			}
			IrNode::Add => OpCode::Add,
			IrNode::Mult => OpCode::Mult,
			IrNode::Div => OpCode::Div,
			IrNode::Sub => OpCode::Sub,
			IrNode::Mod => OpCode::Mod,
			IrNode::And => OpCode::And,
			IrNode::Or => OpCode::Or,
			IrNode::Greater => OpCode::Greater,
			IrNode::Lesser => OpCode::Lesser,
			IrNode::GreaterEq => OpCode::GreaterEq,
			IrNode::LesserEq => OpCode::LesserEq,
			IrNode::NotEq => OpCode::NotEq,
			IrNode::Eq => OpCode::Eq,
			IrNode::NullCo => OpCode::NullCo,
			IrNode::Not => OpCode::Not,
			IrNode::Neg => OpCode::Neg,
			IrNode::Stop => OpCode::Exit,
			IrNode::Ret => OpCode::Ret,
			IrNode::NewInstance => OpCode::NewInstance,
			IrNode::SwapWith(lit) => {
				self.push_opcode(OpCode::SwapWith);
				self.push_literal(lit);
				return;
			}
			IrNode::SetNull => OpCode::SetNull,
			IrNode::Flush => OpCode::Flush,
			IrNode::FlushNull => OpCode::FlushNull,
			IrNode::Index => OpCode::Index,
			IrNode::IndexMut => OpCode::IndexMut,
			IrNode::Call(arity) => match arity {
				0 => OpCode::Call0,
				1 => OpCode::Call1,
				2 => OpCode::Call2,
				3 => OpCode::Call3,
				4 => OpCode::Call4,
				n => {
					self.push_op(OpCode::Call, n);
					return;
				}
			},
			IrNode::CallMethod(arity, id) => {
				let op = match arity {
					0 => OpCode::CallMethod0,
					1 => OpCode::CallMethod1,
					2 => OpCode::CallMethod2,
					3 => OpCode::CallMethod3,
					4 => OpCode::CallMethod4,
					_ => {
						self.push_op(OpCode::CallMethod, CallMethodArgs { id, arity });
						return;
					}
				};
				self.push_opcode(op);
				self.push_arg(id);
				return;
			}
			IrNode::GetProperty(prop) => {
				self.push_opcode(OpCode::GetProperty);
				self.push_arg(prop);
				return;
			}
			IrNode::SetProperty(prop) => {
				self.push_opcode(OpCode::SetProperty);
				self.push_arg(prop);
				return;
			}
			IrNode::RefSetProperty(prop) => {
				self.push_opcode(OpCode::RefSetProperty);
				self.push_arg(prop);
				return;
			}
			IrNode::MakeList(list) => {
				self.push_op(OpCode::MakeList, list);
				return;
			}
		};
		self.push_opcode(code);
	}

	fn literal_to_value(&mut self, literal: IrLiteral) -> Value {
		match literal {
			IrLiteral::Null => Value::Null,
			IrLiteral::Int(v) => Value::Int(v),
			IrLiteral::Float(v) => Value::Float(v),
			IrLiteral::Bool(v) => Value::Bool(v),
			IrLiteral::String(v) => {
				let obj = Object::String(StringObj::from(v));
				let obj_ref = Value::ObjectRef(self.object_pool.len());
				self.object_pool.push(obj);
				obj_ref
			}
			IrLiteral::Function(func) => {
				let address = self.get_label_address(&func.address);
				Value::Function {
					address,
					data: FuncData::new(func.local_count, func.param_count),
				}
			}
			IrLiteral::Class(class) => {
				let mut res = Class {
					type_id: class.type_id,
					name: class.name.map(|name| *name),
					ctor_adress: self.get_label_address(&class.ctor_address),
					fields: hashmap![],
				};

				for (key, field) in class.fields {
					let prop = Field {
						value: FieldKind::Property(Value::Undefined),
						metadata: FieldData::new(field.private, field.readonly),
					};
					res.fields.insert(key, prop);
				}
				for (key, method) in class.methods {
					let proto = Function {
						address: self.get_label_address(&method.address),
						data: FuncData::new(method.local_count, method.param_count),
					};
					let prop = Field {
						value: FieldKind::Method(proto),
						metadata: FieldData::new(method.private, true),
					};
					res.fields.insert(key, prop);
				}
				let obj = Value::ObjectRef(self.object_pool.len());
				self.object_pool.push(res.into());
				obj
			}
			_ => todo!(),
		}
	}

	fn get_label_address(&self, label: &str) -> usize {
		*self
			.label_map
			.get(label)
			.unwrap_or_else(|| panic!("Could not find label {}", label))
	}
}
