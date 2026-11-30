use std::{
	fmt::{Debug, Display},
	ops::{Add, Deref, Index, IndexMut},
};

use serde::{Deserialize, Serialize};

use crate::collections::FileId;

pub trait SpanUtil {
	fn get_span(&self) -> Span;
	fn take_span(self) -> Span;
}

#[derive(Clone, PartialEq, Eq, Hash, Deserialize, Serialize)]
pub struct Spanned<T> {
	pub item: T,
	pub span: Span,
}
impl<T> Spanned<T> {
	pub const fn new(item: T, span: Span) -> Self {
		Self { item, span }
	}
	pub fn box_item(self) -> Spanned<Box<T>> {
		Spanned::new(Box::new(self.item), self.span)
	}
	pub fn swap_item<U>(&self, item: U) -> Spanned<U> {
		Spanned {
			item,
			span: self.span,
		}
	}
}
impl<T: Copy> Copy for Spanned<T> {}
impl<T: IntoIterator> IntoIterator for Spanned<T> {
	type IntoIter = T::IntoIter;
	type Item = T::Item;
	fn into_iter(self) -> Self::IntoIter {
		self.item.into_iter()
	}
}
impl<T> Deref for Spanned<T> {
	type Target = T;
	fn deref(&self) -> &Self::Target {
		&self.item
	}
}
impl<T: Debug> Debug for Spanned<T> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		write!(f, "{:#?}[{}:{}]", self.item, self.span.start, self.span.end)
	}
}
impl<T: Display> Display for Spanned<T> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		write!(f, "{}[{}:{}]", self.item, self.span.start, self.span.end)
	}
}
impl<T> Spanned<Box<T>> {
	pub fn deref_item(self) -> Spanned<T> {
		Spanned::new(*self.item, self.span)
	}
}

impl<T> SpanUtil for Spanned<T> {
	fn get_span(&self) -> Span {
		self.span
	}
	fn take_span(self) -> Span {
		self.span
	}
}
pub trait IntoSpanned {
	fn to_spanned_ref(&self, span: impl SpanUtil) -> Spanned<&Self> {
		Spanned::new(self, span.take_span())
	}
	fn to_spanned(self, span: impl SpanUtil) -> Spanned<Self>
	where
		Self: Sized,
	{
		Spanned::new(self, span.take_span())
	}
	fn as_spanned(&self, span: impl SpanUtil) -> Spanned<Self>
	where
		Self: Clone,
	{
		Spanned::new(self.clone(), span.take_span())
	}
}
impl<T> IntoSpanned for T {}

#[derive(Clone, PartialEq, Eq, Hash, Copy, Deserialize, Serialize)]
pub struct Span {
	pub start: u32,
	pub end: u32,
}
impl Span {
	pub fn new(start: u32, end: u32) -> Self {
		Self { start, end }
	}
	pub fn line_bounds(&self, source: &str) -> Self {
		let bytes = source.as_bytes();

		// Find line start
		let mut line_start = self.start;
		while line_start > 0 && bytes[line_start as usize - 1] != b'\n' {
			line_start -= 1;
		}

		// Find line end
		let mut line_end = self.end;
		while line_end
			< bytes
				.len()
				.try_into()
				.expect("Excepted source to be smaller than 4GB")
			&& bytes[line_end as usize] != b'\n'
		{
			line_end += 1;
		}

		Self::new(line_start, line_end)
	}
	pub fn from_last_line(source: &str) -> Span {
		let bytes = source.as_bytes();
		let end: u32 = bytes
			.len()
			.try_into()
			.expect("Excepted source to be smaller than 4GB");

		// Find where the last line starts
		let mut start = end;
		while start > 0 && bytes[start as usize - 1] != b'\n' {
			start -= 1;
		}

		Span::new(start, end)
	}
}
impl From<(u32, u32)> for Span {
	fn from(value: (u32, u32)) -> Self {
		Self::new(value.0, value.1)
	}
}
impl Debug for Span {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		write!(f, "{}:{}", self.start, self.end)
	}
}

impl Add<Self> for Span {
	type Output = Span;
	fn add(self, rhs: Span) -> Self::Output {
		Self {
			start: self.start,
			end: rhs.end,
		}
	}
}
impl Add<u32> for Span {
	type Output = Span;
	fn add(self, rhs: u32) -> Self::Output {
		Self {
			start: self.start,
			end: self.end + rhs,
		}
	}
}

impl SpanUtil for Span {
	fn get_span(&self) -> Span {
		*self
	}
	fn take_span(self) -> Span {
		self
	}
}

impl Index<Span> for String {
	type Output = str;
	fn index(&self, index: Span) -> &Self::Output {
		&self[index.start as usize..index.end as usize]
	}
}

impl IndexMut<Span> for String {
	fn index_mut(&mut self, index: Span) -> &mut Self::Output {
		&mut self[index.start as usize..index.end as usize]
	}
}
impl Index<Span> for str {
	type Output = str;
	fn index(&self, index: Span) -> &Self::Output {
		&self[index.start as usize..index.end as usize]
	}
}
impl IndexMut<Span> for str {
	fn index_mut(&mut self, index: Span) -> &mut Self::Output {
		&mut self[index.start as usize..index.end as usize]
	}
}
impl ariadne::Span for Span {
	type SourceId = Option<FileId>;
	fn source(&self) -> &Self::SourceId {
		&None
	}
	fn is_empty(&self) -> bool {
		self.start == self.end
	}
	fn contains(&self, offset: usize) -> bool {
		offset <= self.end as usize && offset >= self.start as usize
	}
	fn end(&self) -> usize {
		self.end as usize
	}
	fn start(&self) -> usize {
		self.start as usize
	}
	fn len(&self) -> usize {
		(self.start - self.end) as usize
	}
}
pub trait OkToSpanned<T, U>
where
	T: IntoSpanned,
{
	fn ok_to_spanned(self, span: Span) -> Result<Spanned<T>, U>;
}

impl<T, U> OkToSpanned<T, U> for Result<T, U>
where
	T: IntoSpanned,
{
	fn ok_to_spanned(self, span: Span) -> Result<Spanned<T>, U> {
		Ok(self?.to_spanned(span))
	}
}
