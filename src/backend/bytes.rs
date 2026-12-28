use std::io::{self, ErrorKind};

use crate::{size_of, symbols::SymbolId};
/// Trait for reading  
pub trait ByteRepr
where
	Self: Sized,
{
	const BYTE_WIDTH: usize = size_of!(Self);
	fn write_bytes(&self, buffer: &mut Vec<u8>);
	fn read_bytes_at(buffer: &[u8], offset: usize) -> io::Result<Self>;
	fn read_bytes(buffer: &[u8]) -> io::Result<Self> {
		Self::read_bytes_at(buffer, 0)
	}
	fn to_bytebuffer(&self) -> Vec<u8> {
		let mut buffer = Vec::with_capacity(size_of_val(self));
		self.write_bytes(&mut buffer);
		return buffer;
	}
}

macro_rules! impl_to_le_bytes {
    ($($t:ty),* $(,)?) => {
        $(
            impl ByteRepr for $t {
				fn write_bytes(&self, buffer: &mut Vec<u8>) {
					let bytes = self.to_le_bytes();
					buffer.extend_from_slice(&bytes);
				}
				fn read_bytes_at(buffer: &[u8], offset: usize) -> io::Result<Self>
				where
					Self: Sized,
				{
					let end = offset.checked_add(size_of!(Self)).ok_or_else(|| io::Error::from(ErrorKind::InvalidInput))?;
					let Some(bytes) = buffer.get(offset..end) else {
						return Err(ErrorKind::UnexpectedEof.into());
					};
					let bytes: [u8; size_of!(Self)] = bytes.try_into().unwrap();
					let this = Self::from_le_bytes(bytes);
					return Ok(this);
				}
            }
        )*
    };
}

impl_to_le_bytes!(u8, u16, u32, u64, u128, i8, i16, i32, i64, i128, f32, f64);
impl ByteRepr for usize {
	fn write_bytes(&self, buffer: &mut Vec<u8>) {
		let bytes = &(*self as u64).to_le_bytes();
		buffer.extend_from_slice(bytes);
	}
	fn read_bytes_at(buffer: &[u8], offset: usize) -> io::Result<Self>
	where
		Self: Sized,
	{
		let end = offset.checked_add(size_of!(u64)).ok_or_else(|| io::Error::from(ErrorKind::InvalidInput))?;
		let Some(bytes) = buffer.get(offset..end) else {
			return Err(ErrorKind::UnexpectedEof.into());
		};
		let bytes: [u8; 8] = bytes.try_into().unwrap();
		let this = u64::from_le_bytes(bytes);
		#[cfg(target_pointer_width = "32")]
		if this > usize::MAX as u64 {
			std::hint::cold_path();
			return Err(ErrorKind::InvalidInput.into());
		}
		return Ok(this as usize);
	}
}

impl ByteRepr for isize {
	fn write_bytes(&self, buffer: &mut Vec<u8>) {
		let bytes = &(*self as u64).to_le_bytes();
		buffer.extend_from_slice(bytes);
	}
	fn read_bytes_at(buffer: &[u8], offset: usize) -> io::Result<Self>
	where
		Self: Sized,
	{
		let end = offset.checked_add(size_of!(i64)).ok_or_else(|| io::Error::from(ErrorKind::InvalidInput))?;
		let Some(bytes) = buffer.get(offset..end) else {
			return Err(ErrorKind::UnexpectedEof.into());
		};
		let bytes: [u8; 8] = bytes.try_into().unwrap();
		let this = i64::from_le_bytes(bytes);
		#[cfg(target_pointer_width = "32")]
		if this > isize::MAX as i64 {
			std::hint::cold_path();
			return Err(ErrorKind::InvalidInput.into());
		}
		return Ok(this as isize);
	}
}
impl ByteRepr for SymbolId {
	fn write_bytes(&self, buffer: &mut Vec<u8>) {
		let id = self.0.get();
		id.write_bytes(buffer);
	}
	fn read_bytes_at(buffer: &[u8], offset: usize) -> io::Result<Self> {
		let Some(id) = Self::new(u32::read_bytes_at(buffer, offset)?) else {
			return Err(ErrorKind::InvalidData.into());
		};
		Ok(id)
	}
}
