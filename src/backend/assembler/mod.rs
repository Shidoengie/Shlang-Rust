#[cfg(test)]
mod tests;
use crate::backend::instructions::*;
use crate::backend::vm::values::*;
use crate::frontend::ir::instructions::IrNode;
use crate::frontend::ir::{codegen::Ir, instructions::IrLiteral};
use crate::hashmap;
use crate::symbols::SymbolId;
use std::collections::HashMap;
pub struct Assembler {
	label_map: HashMap<String, usize>,
	ops: Vec<OpCode>,
	op_arguments: Vec<u64>,
	const_pool: Vec<Value>,
	object_pool: Vec<Object>,
	index_map: Vec<Option<usize>>,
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
			op_arguments: vec![],
			index_map: vec![],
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
		self.build_label_map(&ir.ops);

		let globals = ir
			.globals
			.into_iter()
			.map(|lit| self.literal_to_value(lit))
			.collect();

		for node in ir.ops {
			if let IrNode::Label(_) = node {
				continue;
			}
			self.assemble_node(node);
		}
		let span_map = ir.span_map.remap_op_ranges(&self.index_map, self.ops.len());
		ByteCode {
			file_id: ir.file_id,
			ops: std::mem::take(&mut self.ops).into_boxed_slice(),
			op_args: std::mem::take(&mut self.op_arguments).into_boxed_slice(),
			const_pool: std::mem::take(&mut self.const_pool).into_boxed_slice(),
			object_pool: std::mem::take(&mut self.object_pool).into_boxed_slice(),
			span_map,
			global_count: ir.global_count,
			local_count: ir.local_count,
			globals,
			symbol_pool: ir.symbol_pool,
		}
	}

	fn build_label_map(&mut self, ops: &[IrNode]) {
		let mut output_offset = 0;
		for node in ops {
			match node {
				IrNode::Label(name) => {
					self.label_map.insert(name.clone(), output_offset);
					self.index_map.push(None);
				}
				_ => {
					self.index_map.push(Some(output_offset));
					output_offset += 1;
				}
			}
		}
	}
	fn push_literal(&mut self, lit: IrLiteral) {
		let value = self.literal_to_value(lit);
		let idx = self.const_pool.len();
		self.const_pool.push(value);
		self.op_arguments.push(idx as u64);
	}

	fn push_opcode(&mut self, op: OpCode) {
		self.ops.push(op);
	}

	fn push_op(&mut self, op: OpCode, arg: u64) {
		self.ops.push(op);
		self.op_arguments.push(arg);
	}
	fn push_usize_op(&mut self, op: OpCode, arg: usize) {
		self.ops.push(op);
		self.op_arguments.push(arg as u64);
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
				self.push_op(OpCode::LoadLocal, idx as u64);
				return;
			}
			IrNode::StoreLocal(idx) => {
				self.push_op(OpCode::StoreLocal, idx as u64);
				return;
			}
			IrNode::LoadGlobal(idx) => {
				self.push_op(OpCode::LoadGlobal, idx as u64);
				return;
			}
			IrNode::StoreGlobal(idx) => {
				self.push_op(OpCode::StoreGlobal, idx as u64);
				return;
			}
			IrNode::Pop => OpCode::Pop,
			IrNode::Goto(label) => {
				let address = self.get_label_address(&label);
				self.push_op(OpCode::Goto, address as u64);
				return;
			}
			IrNode::Branch(label) => {
				let address = self.get_label_address(&label);
				self.push_op(OpCode::Branch, address as u64);
				return;
			}
			IrNode::NotBranch(label) => {
				let address = self.get_label_address(&label);
				self.push_usize_op(OpCode::NotBranch, address);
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
				0 => OpCode::Call,
				1 => OpCode::Call1,
				2 => OpCode::Call2,
				3 => OpCode::Call3,
				4 => OpCode::Call4,
				n => {
					self.push_op(OpCode::CallN, n as u64);
					return;
				}
			},
			IrNode::CallMethod(arity, id) => {
				let op = match arity {
					0 => OpCode::CallMethod,
					1 => OpCode::CallMethod1,
					2 => OpCode::CallMethod2,
					3 => OpCode::CallMethod3,
					4 => OpCode::CallMethod4,
					_ => {
						self.push_op(OpCode::CallMethodN, CallMethodArgs { id, arity }.into());
						return;
					}
				};
				self.push_opcode(op);
				self.push_symbol(id);
				return;
			}
			IrNode::GetProperty(prop) => {
				self.push_opcode(OpCode::GetProperty);
				self.push_symbol(prop);
				return;
			}
			IrNode::SetProperty(prop) => {
				self.push_opcode(OpCode::SetProperty);
				self.push_symbol(prop);
				return;
			}
			IrNode::RefSetProperty(prop) => {
				self.push_opcode(OpCode::RefSetProperty);
				self.push_symbol(prop);
				return;
			}
			IrNode::MakeList(list) => {
				self.push_usize_op(OpCode::MakeList, list);
				return;
			}
		};
		self.ops.push(code);
	}
	fn push_symbol(&mut self, symbol: SymbolId) {
		self.op_arguments.push(symbol.0.get() as u64);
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
					name: class.name.map(|name| *name),
					ctor_adress: self.get_label_address(&class.ctor_address),
					instance_fields: hashmap![],
					static_fields: hashmap![],
				};
				for (key, field) in class.fields {
					let prop = Field {
						value: FieldKind::Property(Value::Undefined),
						metadata: FieldData::new(field.private, field.readonly),
					};
					if key.is_static {
						res.static_fields.insert(key.id, prop);
					} else {
						res.instance_fields.insert(key.id, prop);
					}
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
					if key.is_static {
						res.static_fields.insert(key.id, prop);
					} else {
						res.instance_fields.insert(key.id, prop);
					}
				}
				let obj = Value::ObjectRef(self.object_pool.len());
				self.object_pool.push(res.into());
				return obj;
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
