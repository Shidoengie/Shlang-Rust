use core::{
	fmt,
	num::{NonZeroU32, ParseIntError as StdParseIntError},
	ops::{BitAnd, BitAndAssign},
	str::FromStr,
};

use serde::{Deserialize, Deserializer, Serialize, Serializer, de::Error};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct NonMaxU32(NonZeroU32);

impl NonMaxU32 {
	pub const fn new(value: u32) -> Option<Self> {
		match NonZeroU32::new(value ^ u32::MAX) {
			None => None,
			Some(value) => Some(Self(value)),
		}
	}

	pub const unsafe fn new_unchecked(value: u32) -> Self {
		Self(unsafe { NonZeroU32::new_unchecked(value ^ u32::MAX) })
	}

	pub const fn get(&self) -> u32 {
		self.0.get() ^ u32::MAX
	}

	pub const ZERO: Self = unsafe { Self::new_unchecked(0) };
	pub const ONE: Self = unsafe { Self::new_unchecked(1) };
	pub const MAX: Self = unsafe { Self::new_unchecked(u32::MAX - 1) };
}

impl Default for NonMaxU32 {
	fn default() -> Self {
		Self::ZERO
	}
}

impl From<NonMaxU32> for u32 {
	fn from(value: NonMaxU32) -> Self {
		value.get()
	}
}

impl From<NonMaxU32> for u64 {
	fn from(value: NonMaxU32) -> Self {
		value.get().into()
	}
}

impl From<NonMaxU32> for u128 {
	fn from(value: NonMaxU32) -> Self {
		value.get().into()
	}
}

impl From<u8> for NonMaxU32 {
	fn from(value: u8) -> Self {
		unsafe { Self::new_unchecked(value.into()) }
	}
}

impl From<u16> for NonMaxU32 {
	fn from(value: u16) -> Self {
		unsafe { Self::new_unchecked(value.into()) }
	}
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TryFromIntError(());

impl fmt::Display for TryFromIntError {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.write_str("out of range integral type conversion attempted")
	}
}

impl std::error::Error for TryFromIntError {}

impl TryFrom<u32> for NonMaxU32 {
	type Error = TryFromIntError;

	fn try_from(value: u32) -> Result<Self, Self::Error> {
		Self::new(value).ok_or(TryFromIntError(()))
	}
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParseIntError(());

impl fmt::Display for ParseIntError {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.write_str("unable to parse integer")
	}
}

impl std::error::Error for ParseIntError {}

impl From<StdParseIntError> for ParseIntError {
	fn from(_: StdParseIntError) -> Self {
		Self(())
	}
}

impl FromStr for NonMaxU32 {
	type Err = ParseIntError;

	fn from_str(value: &str) -> Result<Self, Self::Err> {
		Self::new(value.parse().map_err(ParseIntError::from)?).ok_or(ParseIntError(()))
	}
}

impl Ord for NonMaxU32 {
	fn cmp(&self, other: &Self) -> core::cmp::Ordering {
		self.get().cmp(&other.get())
	}
}

impl PartialOrd for NonMaxU32 {
	fn partial_cmp(&self, other: &Self) -> Option<core::cmp::Ordering> {
		Some(self.cmp(other))
	}
}

impl BitAnd for NonMaxU32 {
	type Output = Self;

	fn bitand(self, rhs: Self) -> Self::Output {
		unsafe { Self::new_unchecked(self.get() & rhs.get()) }
	}
}

impl BitAndAssign for NonMaxU32 {
	fn bitand_assign(&mut self, rhs: Self) {
		*self = *self & rhs;
	}
}

impl BitAnd<u32> for NonMaxU32 {
	type Output = Self;

	fn bitand(self, rhs: u32) -> Self::Output {
		unsafe { Self::new_unchecked(self.get() & rhs) }
	}
}

impl BitAnd<NonMaxU32> for u32 {
	type Output = NonMaxU32;

	fn bitand(self, rhs: NonMaxU32) -> Self::Output {
		unsafe { NonMaxU32::new_unchecked(self & rhs.get()) }
	}
}

impl BitAndAssign<u32> for NonMaxU32 {
	fn bitand_assign(&mut self, rhs: u32) {
		*self = *self & rhs;
	}
}

impl BitAndAssign<NonMaxU32> for u32 {
	fn bitand_assign(&mut self, rhs: NonMaxU32) {
		*self &= rhs.get();
	}
}

impl fmt::Debug for NonMaxU32 {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		fmt::Debug::fmt(&self.get(), f)
	}
}

impl fmt::Display for NonMaxU32 {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		fmt::Display::fmt(&self.get(), f)
	}
}

impl fmt::Binary for NonMaxU32 {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		fmt::Binary::fmt(&self.get(), f)
	}
}

impl fmt::Octal for NonMaxU32 {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		fmt::Octal::fmt(&self.get(), f)
	}
}

impl fmt::LowerHex for NonMaxU32 {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		fmt::LowerHex::fmt(&self.get(), f)
	}
}

impl fmt::UpperHex for NonMaxU32 {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		fmt::UpperHex::fmt(&self.get(), f)
	}
}

impl Serialize for NonMaxU32 {
	fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
	where
		S: Serializer,
	{
		self.get().serialize(serializer)
	}
}

impl<'de> Deserialize<'de> for NonMaxU32 {
	fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
	where
		D: Deserializer<'de>,
	{
		let value = u32::deserialize(deserializer)?;
		Self::new(value).ok_or_else(|| D::Error::custom("value cannot be u32::MAX"))
	}
}

#[cfg(test)]
mod tests {
	use super::NonMaxU32;

	#[test]
	fn preserves_nonmax_values_and_niche_optimization() {
		assert_eq!(NonMaxU32::new(u32::MAX), None);
		assert_eq!(NonMaxU32::new(u32::MAX - 1).unwrap().get(), u32::MAX - 1);
		assert_eq!(
			std::mem::size_of::<NonMaxU32>(),
			std::mem::size_of::<Option<NonMaxU32>>()
		);
	}

	#[test]
	fn serde_round_trips_and_rejects_maximum() {
		let value = NonMaxU32::new(42).unwrap();
		let encoded = serde_json::to_string(&value).unwrap();
		assert_eq!(encoded, "42");
		assert_eq!(serde_json::from_str::<NonMaxU32>(&encoded).unwrap(), value);
		assert!(serde_json::from_str::<NonMaxU32>("4294967295").is_err());
	}
}
