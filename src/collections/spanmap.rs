use std::{fmt::Debug, ops::Index};

use crate::collections::spans::{IntoSpanned, Span, Spanned};
use serde::{Deserialize, Serialize};

#[derive(Clone, Default, Deserialize, Serialize)]
pub struct SpanMap {
	/// The map is a vector of `((start, stop), Span)`.
	/// **NO Invariants**:  Ranges can overlap and the vector is unsorted.
	map: Vec<Spanned<(usize, usize)>>,
}
impl Debug for SpanMap {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		write!(f, "SpanMap {{")?;
		if !self.map.is_empty() {
			writeln!(f)?;
		}
		for entry in self.map.iter() {
			let Spanned { item, span } = entry;
			writeln!(
				f,
				"    {start_index}..{stop_index} = Span[{start_range},{end_range}],",
				start_index = item.0,
				stop_index = item.1,
				start_range = span.start,
				end_range = span.end
			)?;
		}
		write!(f, "}}")?;
		Ok(())
	}
}
impl SpanMap {
	/// Creates a new empty span maps
	pub fn new() -> Self {
		Self::default()
	}

	/// Adds a new span.  No checks are performed.
	/// Ranges are half-open: `[start, stop)`.
	pub fn push(&mut self, start: usize, stop: usize, span: Span) {
		self.map.push((start, stop).to_spanned(span));
	}

	/// Checks if the given range `[start, stop)` overlaps with any existing span.
	pub fn has_op_range(&self, start: usize, stop: usize) -> bool {
		if start >= stop {
			return false; // Invalid range, no overlap possible
		}

		for Spanned {
			item: (r_start, r_stop),
			span: _,
		} in &self.map
		{
			if *r_start < stop && start < *r_stop {
				return true;
			}
		}

		false
	}

	fn translate_index(old_index: usize, mapping: &[i32]) -> usize {
		let mut output_index = 0usize;

		for (index, &growth) in mapping.iter().enumerate() {
			if index == old_index {
				return output_index;
			}

			let output_size = match growth {
				-1 => 0,
				0 => 1,
				growth if growth > 0 => 1usize + growth as usize,
				_ => panic!("invalid index growth: {growth}"),
			};
			output_index = output_index
				.checked_add(output_size)
				.expect("index growth mapping exceeds usize");
		}

		output_index
	}

	/// Translates span ranges from a label-inclusive IR op stream into a label-stripped bytecode stream.
	///
	/// Each mapping entry describes the output size change for one old index:
	/// `-1` removes it, `0` keeps one output index, and a positive value adds that
	/// many output indexes.
	pub fn remap_op_ranges(&self, mapping: &[i32]) -> Self {
		let mut result = Self::new();

		for entry in &self.map {
			let (start, stop) = entry.item;
			let mapped_start = Self::translate_index(start, mapping);
			let mapped_stop = Self::translate_index(stop, mapping);

			if mapped_start < mapped_stop {
				result.push(mapped_start, mapped_stop, entry.span);
			}
		}

		result
	}

	/// Gets a reference to the span containing a given `op_index`. Returns the most specific match (smallest range containing index).
	/// Ranges are treated as half-open: `[start, stop)`.
	pub fn get(&self, op_index: usize) -> Option<&Span> {
		let mut best_span: Option<&Span> = None;
		let mut best_len: Option<usize> = None;

		for Spanned {
			item: (start, stop),
			span,
		} in &self.map
		{
			if op_index >= *start && op_index < *stop {
				let len = stop - start;

				match best_len {
					Some(best_length) => {
						if len < best_length {
							best_span = Some(span);
							best_len = Some(len);
						}
					}
					None => {
						// If no best span exists, this is the first match, so it's the best for now
						best_span = Some(span);
						best_len = Some(len);
					}
				}
			}
		}

		best_span
	}
}

#[cfg(test)]
mod tests {
	use super::SpanMap;
	use crate::collections::spans::Span;

	fn span() -> Span {
		Span::new(0, 1)
	}

	#[test]
	fn remap_op_ranges_maps_growth_and_removal() {
		let mut map = SpanMap::new();
		map.push(0, 3, span());
		map.push(0, 1, span());
		map.push(1, 3, span());
		map.push(2, 3, span());

		let remapped = map.remap_op_ranges(&[-1, 0, 1]);

		assert_eq!(remapped.map.len(), 3);
		assert_eq!(remapped.map[0].item, (0, 3));
		assert_eq!(remapped.map[1].item, (0, 3));
		assert_eq!(remapped.map[2].item, (1, 3));
	}

	#[test]
	fn remap_op_ranges_uses_boundaries_around_removed_indexes() {
		let mut map = SpanMap::new();
		map.push(0, 2, span());
		map.push(1, 2, span());
		map.push(2, 3, span());
		map.push(1, 3, span());

		let remapped = map.remap_op_ranges(&[0, -1, 1]);

		assert_eq!(remapped.map.len(), 3);
		assert_eq!(remapped.map[0].item, (0, 1));
		assert_eq!(remapped.map[1].item, (1, 3));
		assert_eq!(remapped.map[2].item, (1, 3));
	}
}

/// Allows `span_map[op_index]` access.
///
/// # Panics
/// Panics if `op_index` is not contained within any span range.
impl Index<usize> for SpanMap {
	type Output = Span;

	fn index(&self, index: usize) -> &Self::Output {
		self.get(index)
			.expect("Index out of bounds of any span range")
	}
}
