use std::{
	fmt::{self, Display},
	ops::Index,
};

use serde::{Deserialize, Serialize};

use crate::collections::{NonMaxU32, Spanned, indexset::IndexSet};
pub type Symbol = Spanned<SymbolId>;
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct SymbolId(pub(crate) NonMaxU32);

impl Display for SymbolId {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		write!(f, "sym#{}", self.0)
	}
}
impl SymbolId {
	/// Creates a symbol ID without checking that the value is valid.
	///
	/// # Safety
	/// `inp` must not be `u32::MAX`.
	pub unsafe fn new_unchecked(inp: u32) -> Self {
		SymbolId(unsafe { NonMaxU32::new_unchecked(inp) })
	}
	pub fn new(inp: u32) -> Option<Self> {
		let id = NonMaxU32::new(inp)?;
		Some(Self(id))
	}
}

impl fmt::Debug for SymbolId {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		if self.0 > unsafe { NonMaxU32::new_unchecked(99999999) } && f.alternate() {
			f.debug_tuple("SymbolId").field(&self.0).finish()
		} else {
			write!(f, "SymbolId({})", self.0)
		}
	}
}

#[derive(Default, Clone, Deserialize, Serialize)]
#[serde(bound(deserialize = "'de: 'a"))]
pub struct SymbolArray<'a> {
	inner: Box<[&'a str]>,
}
impl SymbolArray<'_> {
	pub(crate) fn get(&self, id: SymbolId) -> Option<&str> {
		self.inner.get(id.0.get() as usize).copied()
	}
}
impl fmt::Debug for SymbolArray<'_> {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.write_str("SymbolArray ")?;
		f.debug_map()
			.entries(self.inner.iter().enumerate())
			.finish()
	}
}
impl<'a> Index<SymbolId> for SymbolArray<'a> {
	type Output = str;
	fn index(&self, index: SymbolId) -> &Self::Output {
		self.inner[index.0.get() as usize]
	}
}
#[derive(Debug, Default, Clone)]
pub struct SymbolSet<'a> {
	inner: IndexSet<&'a str>,
}

impl<'a> SymbolSet<'a> {
	pub fn new() -> Self {
		Self::default()
	}
	pub fn from_vars(vars: &'a [&'a str]) -> Self {
		let mut inner: IndexSet<&str> = IndexSet::new();
		for var in vars.iter() {
			inner.push(var.as_ref());
		}
		Self { inner }
	}
	pub fn push(&mut self, data: &'a str) -> SymbolId {
		let id = self.inner.push(data);
		assert!(
			id < u32::MAX as usize,
			"Id surpassed the (32/64)-bit unsigned integer limit"
		);
		let id = NonMaxU32::new(id as u32).unwrap();
		SymbolId(id)
	}
	pub fn into_packed(mut self) -> SymbolArray<'a> {
		let flushed = self.inner.flush();
		SymbolArray {
			inner: flushed.into_boxed_slice(),
		}
	}
}
#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash, Deserialize, Serialize)]
pub struct FieldKey {
	pub id: SymbolId,
	pub is_static: bool,
}
impl PartialOrd for FieldKey {
	fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
		Some(self.cmp(other))
	}
}
impl Ord for FieldKey {
	fn cmp(&self, other: &Self) -> std::cmp::Ordering {
		self.id
			.cmp(&other.id)
			.then_with(|| self.is_static.cmp(&other.is_static))
	}
}
impl FieldKey {
	pub fn new(id: SymbolId, is_static: bool) -> Self {
		Self { id, is_static }
	}
}

pub(crate) mod field_key_map {
	use std::collections::HashMap;

	use serde::{Deserialize, Deserializer, Serialize, Serializer};

	use super::FieldKey;

	pub fn serialize<S, V>(map: &HashMap<FieldKey, V>, serializer: S) -> Result<S::Ok, S::Error>
	where
		S: Serializer,
		V: Serialize,
	{
		map.iter().collect::<Vec<_>>().serialize(serializer)
	}

	pub fn deserialize<'de, D, V>(deserializer: D) -> Result<HashMap<FieldKey, V>, D::Error>
	where
		D: Deserializer<'de>,
		V: Deserialize<'de>,
	{
		Vec::<(FieldKey, V)>::deserialize(deserializer).map(|entries| entries.into_iter().collect())
	}
}
