use ariadne::{ReportBuilder, ReportKind};

use crate::lang_errors::{ErrorBox, LangError, LangSpan, MsgBuilder};

#[derive(Debug)]
pub enum GenErr {
	InvalidAssignTarget,
	BreakOutsideLoop,
	ContinueOutsideLoop,
	InvalidSyntax,
	TooManyArguments(usize),
	Unspecified(String),
}
impl LangError for ErrorBox<GenErr> {
	fn msg(&self) -> ReportBuilder<LangSpan, ReportKind> {
		match &self.kind {
			GenErr::Unspecified(err) => {
				MsgBuilder::build_unspecified_err(err.to_string(), self.span)
			}
			GenErr::BreakOutsideLoop => {
				MsgBuilder::build_err("`break` used outside of a loop.", self.span)
					.with_err_label("`break` used here.")
					.with_note("`break` and `continue` can only be used whilst inside a loop.")
					.get_inner()
			}
			GenErr::ContinueOutsideLoop => {
				MsgBuilder::build_err("`continue` used outside of a loop.", self.span)
					.with_err_label("`continue` used here.")
					.with_note("`continue` and `break` can only be used whilst inside a loop.")
					.get_inner()
			}
			GenErr::TooManyArguments(arg_len) => {
				MsgBuilder::build_err("Too many arguments", self.span)
					.with_err_label(format!(
						"This expression goes beyond the limit of valid arguments, as it has {arg_len} {arg_msg}.",
						arg_msg = if arg_len == &1usize {
							"argument"
						} else {
							"arguments"
						}
					))
					.with_note("Any given argument list can only have atmost 255 arguments.")
					.get_inner()
			}
			GenErr::InvalidAssignTarget => {
				MsgBuilder::build_err("Invalid assignment target", self.span)
					.with_err_label("You cannot assign a value to this expression.")
					.get_inner()
			}

			GenErr::InvalidSyntax => MsgBuilder::build_err("Invalid syntax", self.span)
				.with_err_label("This syntax is invalid.")
				.get_inner(),
		}
	}
}
