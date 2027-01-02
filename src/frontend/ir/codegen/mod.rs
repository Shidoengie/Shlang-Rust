mod error;
use std::collections::HashMap;

pub use error::GenErr;

use super::instructions::{IrNode as Op, *};
use crate::{
	collections::{FileId, NonMaxU32, Span, Spanned, spans::IntoSpanned},
	frontend::{
		nameres::{
			VarId,
			resolved_nodes::{
				self as res, RNodeSpan, ResolvedAst, ResolvedAstNode, ResolvedNode as RNode,
			},
		},
		opkind::*,
	},
	lang_errors::{ErrorBox, ToErrorBox},
	symbols::{FieldKey, SymbolId},
};

pub type Result<T = ()> = std::result::Result<T, ErrorBox<GenErr>>;
fn bail_fn<T>(err: GenErr, span: Span, file_id: FileId) -> Result<T> {
	Err(err.to_errorbox(span, file_id))
}
macro_rules! bail {
	($($reason:tt)*) => {
		return bail_fn(GenErr::$($reason)*)
	};
}
impl From<BinaryOp> for Op {
	fn from(value: BinaryOp) -> Self {
		use BinaryOp as Bin;
		match value {
			Bin::Add => Op::Add,
			Bin::Subtract => Op::Sub,
			Bin::Divide => Op::Div,
			Bin::Greater => Op::Greater,
			Bin::IsEqual => Op::Eq,
			Bin::IsDifferent => Op::NotEq,
			Bin::NullCoalescing => Op::NullCo,
			Bin::Or => Op::Or,
			Bin::Multiply => Op::Mult,
			Bin::Modulo => Op::Mod,
			Bin::GreaterOrEqual => Op::GreaterEq,
			Bin::And => Op::And,
			Bin::Lesser => Op::Lesser,
			Bin::LesserOrEqual => Op::LesserEq,
		}
	}
}

/// `IRgen` is responsible for traversing the Resolved AST (`RNode`) and
/// generating a linear stream of virtual machine instructions (`OpCode`).
pub struct IRgen {
	file_id: crate::collections::FileId,

	label_counter: usize,
	loop_stack: Vec<usize>,
	globals: Vec<IrLiteral>,
	functions: Vec<Spanned<Op>>,
	type_counter: u32,
}

impl Default for IRgen {
	fn default() -> Self {
		Self {
			file_id: crate::collections::FileId::ANON,
			label_counter: 0,
			loop_stack: Default::default(),
			globals: Default::default(),
			functions: Default::default(),
			type_counter: 0,
		}
	}
}

impl IRgen {
	pub fn new() -> Self {
		Self {
			loop_stack: Vec::with_capacity(4),
			..Default::default()
		}
	}

	/// Generates bytecode and a source map for a single expression.
	pub fn generate_expr(expr: ResolvedAstNode) -> Result<Ir> {
		let mut codegen = Self {
			file_id: expr.file_id,
			globals: Vec::with_capacity(expr.global_count as usize),
			loop_stack: Vec::with_capacity(4),
			..Default::default()
		};
		let mut bytecode = Vec::new();
		let stop_span = Span::new(expr.node.span.end - 1, expr.node.span.end);
		codegen.node_gen(expr.node, &mut bytecode)?;
		bytecode.push(Op::Stop.to_spanned(stop_span));
		bytecode.append(&mut codegen.functions);
		Ok(Ir {
			file_id: expr.file_id,
			ops: bytecode,
			globals: codegen.globals,
			global_count: expr.global_count as usize,
			symbol_pool: expr.symbol_pool,
			local_count: expr.local_count,
		})
	}

	/// Generates bytecode and a source map for a full program.
	pub fn generate(prog: ResolvedAst) -> Result<Ir> {
		let mut codegen = Self {
			file_id: prog.file_id,
			globals: Vec::with_capacity(prog.global_count as usize),
			loop_stack: Vec::with_capacity(4),
			..Default::default()
		};
		let mut bytecode = Vec::new();
		let stop_span = Span::new(prog.proc_span.end - 1, prog.proc_span.end);

		codegen.gen_top_level(prog.proc, &mut bytecode)?;
		bytecode.push(Op::Stop.to_spanned(stop_span));
		bytecode.append(&mut codegen.functions);

		Ok(Ir {
			file_id: prog.file_id,
			ops: bytecode,
			globals: codegen.globals,
			global_count: prog.global_count as usize,
			local_count: prog.local_count,
			symbol_pool: prog.symbol_pool,
		})
	}
}

impl IRgen {
	fn gen_top_level(
		&mut self,
		prog: Vec<Spanned<RNode>>,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		for node in prog {
			self.node_gen(node, bytecode)?;
		}
		Ok(())
	}

	fn gen_label_name(&mut self, name: &str) -> String {
		let name = format!("{name}@{}", self.label_counter);
		self.label_counter += 1;
		name
	}

	fn get_label_name(&self, name: &str) -> String {
		format!("{name}@{}", self.label_counter)
	}
	fn gen_label_header(&mut self, name: &str) -> (String, String) {
		let start = format!("{name}_start@{}", self.label_counter);
		let end = format!("{name}_end@{}", self.label_counter);
		self.label_counter += 1;
		(start, end)
	}
	/// Helper to generate a `Push` instruction for a literal value.
	fn push_val(&mut self, val: IrLiteral, span: Span, bytecode: &mut Vec<Spanned<Op>>) {
		bytecode.push(Op::Push(val).to_spanned(span));
	}

	fn gen_literal(&mut self, literal: res::Literal, span: Span) -> Result<IrLiteral> {
		let lit = match literal {
			res::Literal::Null => IrLiteral::Null,
			res::Literal::Float(num) => IrLiteral::Float(num),
			res::Literal::Int(num) => IrLiteral::Int(num),
			res::Literal::Bool(cond) => IrLiteral::Bool(cond),
			res::Literal::String(txt) => IrLiteral::String(txt),
			res::Literal::FunctionLit(func) => self.gen_func_lit(func, span)?.into(),
		};
		Ok(lit)
	}
}

impl IRgen {
	/// Generates `left`, `right`, then the `op` to act on them.
	fn gen_binary(
		&mut self,
		node: res::BinaryNode,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		self.node_gen(node.left, bytecode)?;
		self.node_gen(node.right, bytecode)?;

		let op: Op = node.kind.into();
		bytecode.push(op.to_spanned(span));
		Ok(())
	}

	/// Generates `expr`, then the `op` to act on it.
	fn gen_unary(
		&mut self,
		kind: UnaryOp,
		expr: RNodeSpan,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		self.node_gen(expr, bytecode)?;
		let op = match kind {
			UnaryOp::Negative => Op::Neg,
			UnaryOp::Not => Op::Not,
		};
		bytecode.push(op.to_spanned(span));
		Ok(())
	}
}

impl IRgen {
	/// Generates the expression's value, then stores it in a local.
	fn gen_vardecl(
		&mut self,
		decl: res::Decl,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		let res::Decl { id, expr } = decl;
		let expr_span = expr.span;
		let expr = *expr.item;
		match id {
			VarId::Global(id) => {
				match expr {
					RNode::ComplexLiteral(_) => {
						self.globals.push(IrLiteral::Null);
					}
					RNode::Literal(literal) => {
						let lit = self.gen_literal(literal, expr_span)?;
						self.globals.push(lit);
						return Ok(());
					}
					expr => self.node_gen(Spanned::new(expr, expr_span), bytecode)?,
				}
				bytecode.push(Op::StoreGlobal(id).to_spanned(span));
			}
			VarId::Local(id) => {
				self.node_gen(Spanned::new(expr, expr_span), bytecode)?;
				bytecode.push(Op::StoreLocal(id).to_spanned(span));
			}
		}
		Ok(())
	}

	fn gen_assignment(
		&mut self,
		target: RNodeSpan,
		value: RNodeSpan,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		match target.item {
			RNode::Variable { id } => {
				self.node_gen(value, bytecode)?;
				bytecode.push(match id {
					VarId::Global(id) => Op::StoreGlobal(id),
					VarId::Local(id) => Op::StoreLocal(id),
				}.to_spanned(span));
			}
			RNode::Index { target, index } => {
				self.node_gen(value, bytecode)?;
				self.node_gen(index.deref_item(), bytecode)?;
				self.node_gen(target.deref_item(), bytecode)?;
				bytecode.push(Op::IndexMut.to_spanned(span));
			}
			RNode::FieldAccess(target, kind) => {
				let res::AccessType::Property(prop) = kind.item else {
					bail!(InvalidAssignTarget, target.span, self.file_id);
				};
				self.node_gen(value, bytecode)?;
				self.node_gen(target.deref_item(), bytecode)?;
				bytecode.push(Op::SetProperty(prop).to_spanned(span));
			}
			_ => {
				bail!(InvalidAssignTarget, target.span, self.file_id);
			}
		};
		Ok(())
	}

	/// Generates an instruction to load a variable's value onto the stack.
	fn gen_variable_load(
		&mut self,
		id: VarId,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		bytecode.push(match id {
			VarId::Global(id) => Op::LoadGlobal(id),
			VarId::Local(id) => Op::LoadLocal(id),
		}.to_spanned(span));
		Ok(())
	}
}

impl IRgen {
	/// Generates code for a sequence of statements and returns the number of new locals.
	fn gen_block(&mut self, block: res::Block, bytecode: &mut Vec<Spanned<Op>>) -> Result {
		let span = block.span;
		if block.is_empty() {
			bytecode.push(Op::Push(IrLiteral::Null).to_spanned(span));
		}
		let yields_value = matches!(
			block.last(),
			Some(Spanned {
				span: _,
				item: RNode::Result(_)
			})
		);
		for node in block {
			if let RNode::Result(node) = node.item {
				self.node_gen(node.deref_item(), bytecode)?;
				continue;
			}
			self.node_gen(node, bytecode)?;
			if bytecode.last().is_some_and(|op| matches!(&op.item, Op::Push(_))) {
				bytecode.pop();
				continue;
			};
		}
		if !yields_value {
			bytecode.push(Op::FlushNull.to_spanned(span))
		}
		Ok(())
	}

	fn gen_branch(
		&mut self,
		branch: res::Branch,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		if branch.if_block.is_empty()
			&& branch
				.else_block
				.as_ref()
				.is_some_and(|else_block| else_block.is_empty())
		{
			return Ok(());
		}
		self.node_gen(branch.condition.deref_item(), bytecode)?;

		let branch_op_index = bytecode.len();
		bytecode.push(Op::NoOp.to_spanned(span));
		self.gen_block(branch.if_block, bytecode)?;
		let if_block_end_index = bytecode.len();
		if let Some(else_block) = branch.else_block {
			bytecode.push(Op::NoOp.to_spanned(span));
			let else_label = self.gen_label_name("else");
			bytecode[branch_op_index].item = Op::Branch(else_label.clone());
			bytecode.push(Op::Label(else_label).to_spanned(span));
			self.gen_block(else_block, bytecode)?;

			let end_if_label = self.gen_label_name("end_if");
			bytecode[if_block_end_index].item = Op::Goto(end_if_label.clone());
			bytecode.push(Op::Label(end_if_label).to_spanned(span));
		} else {
			let end_if_label = self.gen_label_name("end_if");
			bytecode[branch_op_index].item = Op::Branch(end_if_label.clone());
			bytecode.push(Op::Label(end_if_label).to_spanned(span));
		}

		Ok(())
	}

	fn gen_loop(
		&mut self,
		block: res::Block,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		self.loop_stack.push(self.label_counter);
		let (start_label, end_label) = self.gen_label_header("loop");
		bytecode.push(Op::Label(start_label.clone()).to_spanned(span));
		self.gen_block(block, bytecode)?;
		bytecode.push(Op::Goto(start_label).to_spanned(span));
		bytecode.push(Op::Label(end_label.clone()).to_spanned(span));
		self.loop_stack.pop();
		Ok(())
	}
	/// Generates a loop with a conditional exit and a jump back to the start.
	fn gen_while(
		&mut self,
		condition: RNodeSpan,
		block: res::Block,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		self.loop_stack.push(self.label_counter);
		let (start_label, end_label) = self.gen_label_header("loop");
		bytecode.push(Op::Label(start_label.clone()).to_spanned(span));
		self.node_gen(condition, bytecode)?;
		let block_start_index = bytecode.len();
		bytecode.push(Op::NoOp.to_spanned(span));
		self.gen_block(block, bytecode)?;
		bytecode[block_start_index].item = Op::Branch(end_label.clone());
		bytecode.push(Op::Goto(start_label).to_spanned(span));
		bytecode.push(Op::Label(end_label.clone()).to_spanned(span));
		self.loop_stack.pop();
		Ok(())
	}
}

impl IRgen {
	/// Compiles a function's body and wraps it in a callable `Function` value.
	fn gen_func_lit(&mut self, func: res::FunctionLit, span: Span) -> Result<Function> {
		if func.args.len() > u8::MAX.into() {
			bail!(TooManyArguments(func.args.len()), span, self.file_id);
		}
		let param_count = func.args.len() as u8;
		let local_count = (param_count as u16)
			.checked_add(func.local_count)
			.ok_or_else(|| {
				GenErr::Unspecified("function local count exceeds u16".to_owned())
					.to_errorbox(span, self.file_id)
			})?;

		let (func_start_label, func_end_label) = self.gen_label_header("func");
		let func_header = Op::Label(func_start_label.clone()).to_spanned(span);

		let mut func_body = vec![];
		let mut has_result = false;
		if let Some(last) = func.block.last() {
			has_result = matches!(last.item, RNode::Result(_));
			self.gen_block(func.block, &mut func_body)?;
		};

		if !has_result {
			func_body.push(Op::Push(IrLiteral::Null).to_spanned(span));
		}
		func_body.push(Op::Ret.to_spanned(span));

		let func_footer = Op::Label(func_end_label).to_spanned(span);
		let val = Function {
			address: func_start_label,
			local_count,
			param_count,
		};
		self.functions.push(func_header);
		self.functions.append(&mut func_body);
		self.functions.push(func_footer);
		Ok(val)
	}

	/// Generates code to evaluate arguments, then the callee, then call.
	fn gen_call(
		&mut self,
		callee: RNodeSpan,
		args: Vec<RNodeSpan>,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		let arg_len = args.len();
		if arg_len > u8::MAX.into() {
			bail!(TooManyArguments(arg_len), span, self.file_id);
		}

		for node in args {
			self.node_gen(node, bytecode)?;
		}
		self.node_gen(callee, bytecode)?;
		bytecode.push(Op::Call(arg_len as u8).to_spanned(span));
		Ok(())
	}

	/// Generates the return value, then the `Ret` instruction.
	fn gen_return(
		&mut self,
		expr: RNodeSpan,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		self.node_gen(expr, bytecode)?;
		bytecode.push(Op::Ret.to_spanned(span));
		Ok(())
	}
}
impl IRgen {
	fn gen_list(
		&mut self,
		list: Vec<Spanned<RNode>>,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		let len = list.len();
		for item in list {
			self.node_gen(item, bytecode)?;
		}
		bytecode.push(Op::MakeList(len).to_spanned(span));
		Ok(())
	}
}
impl IRgen {
	fn gen_class(
		&mut self,
		class: res::ClassLit,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		let class_index = bytecode.len();
		bytecode.push(Op::NoOp.to_spanned(span));
		let (ctor_address, ctor_end_address) = self.gen_label_header("ctor");
		let Some(type_id) = NonMaxU32::new(self.type_counter) else {
			bail!(
				Unspecified("Invalid type id ".to_owned()),
				span,
				self.file_id
			)
		};
		let mut translated = ClassLit {
			type_id,
			name: class.name,
			fields: HashMap::with_capacity(class.fields.len()),
			methods: HashMap::with_capacity(class.fields.len()),
			ctor_address: ctor_address.clone(),
		};
		let ctor_header = IrNode::Label(ctor_address).to_spanned(span);
		let mut ctor_body = vec![];
		for field in class.fields.into_iter() {
			let key = field.0;
			let field_info = self.gen_field(field, bytecode, &mut ctor_body)?;
			translated.fields.insert(key, field_info);
		}
		for method in class.methods {
			translated
				.methods
				.insert(method.0, self.gen_method(method.1.item, method.1.span)?);
		}
		bytecode[class_index].item = IrNode::Push(IrLiteral::Class(translated));
		match class.id {
			VarId::Global(id) => {
				bytecode.push(IrNode::StoreGlobal(id).to_spanned(span));
				if class.name.is_none() {
					bytecode.push(IrNode::LoadGlobal(id).to_spanned(span));
				}
			}
			VarId::Local(id) => {
				bytecode.push(IrNode::StoreLocal(id).to_spanned(span));
				if class.name.is_none() {
					bytecode.push(IrNode::LoadLocal(id).to_spanned(span));
				}
			}
		}
		let ctor_footer = IrNode::Label(ctor_end_address).to_spanned(span);
		self.functions.push(ctor_header);
		self.functions.append(&mut ctor_body);
		self.functions.push(IrNode::Ret.to_spanned(span));
		self.functions.push(ctor_footer);
		Ok(())
	}
	fn gen_method(&mut self, method: res::Method, span: Span) -> Result<Method> {
		let proto = res::FunctionLit {
			block: method.block,

			local_count: method.local_count,
			args: method.args,
		};
		let func = self.gen_func_lit(proto, span)?;
		let method = Method {
			address: func.address,
			local_count: func.local_count,
			param_count: func.param_count,
			private: method.private,
		};
		Ok(method)
	}
	fn gen_field(
		&mut self,
		(name, prop): (FieldKey, Spanned<res::Field>),
		bytecode: &mut Vec<Spanned<Op>>,
		ctor_body: &mut Vec<Spanned<Op>>,
	) -> Result<Field> {
		let prop_span = prop.span;
		let field = Field {
			private: prop.private,
			readonly: prop.readonly,
		};
		match prop.item.default {
			Some(prop) if name.is_static => {
				let span = prop.span;
				self.node_gen(prop, bytecode)?;
				bytecode.push(Op::RefSetProperty(name.id).to_spanned(span));
			}
			Some(prop) => {
				self.node_gen(prop, ctor_body)?;
				ctor_body.push(Op::RefSetProperty(name.id).to_spanned(prop_span));
			}
			None => {}
		}
		Ok(field)
	}
}
impl IRgen {
	fn gen_property_access(
		&mut self,
		target: RNodeSpan,
		property: SymbolId,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		self.node_gen(target, bytecode)?;
		bytecode.push(Op::GetProperty(property).to_spanned(span));
		Ok(())
	}

	fn gen_method_access(
		&mut self,
		target: RNodeSpan,
		method: res::MethodAccess,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		let arg_len = method.args.len();
		if arg_len > u8::MAX.into() {
			bail!(TooManyArguments(arg_len), span, self.file_id);
		}
		for arg in method.args {
			self.node_gen(arg, bytecode)?;
		}
		self.node_gen(target, bytecode)?;
		bytecode.push(Op::CallMethod(arg_len as u8, method.callee).to_spanned(span));
		Ok(())
	}
	fn gen_field_access(
		&mut self,
		expr: Spanned<RNode>,
		kind: Spanned<res::AccessType>,
		span: Span,
		bytecode: &mut Vec<Spanned<Op>>,
	) -> Result {
		match kind.item {
			res::AccessType::Method(method) => {
				self.gen_method_access(expr, method, span, bytecode)?
			}
			res::AccessType::Property(prop) => {
				self.gen_property_access(expr, prop, kind.span, bytecode)?
			}
		}
		Ok(())
	}
}
impl IRgen {
	/// Dispatches bytecode generation to a specific function based on the node's type.
	fn node_gen(&mut self, node: RNodeSpan, bytecode: &mut Vec<Spanned<Op>>) -> Result {
		let span = node.span;
		match node.item {
			RNode::Index { target, index } => {
				self.node_gen(index.deref_item(), bytecode)?;
				self.node_gen(target.deref_item(), bytecode)?;
				bytecode.push(Op::Index.to_spanned(span));
			}
			RNode::BinaryNode(bin) => self.gen_binary(*bin, span, bytecode)?,
			RNode::UnaryNode(kind, expr) => {
				self.gen_unary(kind, expr.deref_item(), span, bytecode)?
			}
			RNode::Decl(decl) => self.gen_vardecl(decl, span, bytecode)?,
			RNode::Assignment { target, value } => {
				self.gen_assignment(target.deref_item(), value.deref_item(), span, bytecode)?
			}
			RNode::DoBlock(block) => {
				self.gen_block(block, bytecode)?;
			}
			RNode::Variable { id } => self.gen_variable_load(id, span, bytecode)?,
			RNode::Branch(branch) => self.gen_branch(branch, span, bytecode)?,
			RNode::While { condition, block } => {
				self.gen_while(condition.deref_item(), block, span, bytecode)?
			}
			RNode::Loop(block) => {
				self.gen_loop(block, span, bytecode)?;
			}
			RNode::Call { callee, args } => {
				self.gen_call(callee.deref_item(), args, span, bytecode)?
			}
			RNode::Continue => {
				let Some(loopid) = self.loop_stack.last() else {
					bail!(ContinueOutsideLoop, node.span, self.file_id);
				};
				bytecode.push(Op::Goto(format!("loop_start@{loopid}")).to_spanned(span))
			}
			RNode::Break => {
				let Some(loopid) = self.loop_stack.last() else {
					bail!(BreakOutsideLoop, node.span, self.file_id);
				};
				bytecode.push(Op::Goto(format!("loop_end@{loopid}")).to_spanned(span))
			}

			RNode::Return(expr) => self.gen_return(expr.deref_item(), span, bytecode)?,
			RNode::Literal(literal) => {
				let lit = self.gen_literal(literal, span)?;
				self.push_val(lit, span, bytecode);
			}
			RNode::ComplexLiteral(literal) => match literal {
				res::ComplexLiteral::ListLit(lit) => self.gen_list(lit, span, bytecode)?,
				res::ComplexLiteral::ClassLit(class) => self.gen_class(class, span, bytecode)?,
				res::ComplexLiteral::RecordLit(_) => todo!(),
			},
			RNode::FieldAccess(expr, kind) => {
				self.gen_field_access(expr.deref_item(), kind, span, bytecode)?;
			}
			RNode::Result(node) => self.node_gen(node.deref_item(), bytecode)?,
			RNode::Constructor { target, params } => {
				self.node_gen(target.deref_item(), bytecode)?;
				bytecode.push(Op::NewInstance.to_spanned(span));
				//sorts hashmaps on debug as to not give me an aneurism when debugging :)
				#[cfg(debug_assertions)]
				let params = {
					let mut collected: Vec<(SymbolId, RNodeSpan)> = params.into_iter().collect();
					collected.sort_unstable_by_key(|(left, _)| *left);
					collected
				};
				for (key, param) in params {
					let param_span = param.span;
					self.node_gen(param, bytecode)?;
					bytecode.push(Op::RefSetProperty(key).to_spanned(param_span));
				}
			}
			RNode::ForLoop {
				loop_var: _,
				list: _,
				block: _,
			} => todo!(),
		};
		Ok(())
	}
}
