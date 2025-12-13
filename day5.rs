use std::{collections::BTreeMap, io};

// half-exclusive
fn sanitize_range(ranges: &[(u64, u64)]) -> Vec<(u64, u64)> {
	let mut ranges = ranges.to_vec();
	ranges.sort_unstable();
	let mut new_ranges = Vec::with_capacity(ranges.len());
	for (start, end) in ranges {
		if let Some((_, last_end)) = new_ranges.last_mut()
			&& start <= *last_end
		{
			*last_end = (*last_end).max(end + 1);
		} else {
			new_ranges.push((start, end + 1));
		}
	}
	new_ranges
}

fn part1(ranges: &[(u64, u64)], items: &[u64]) -> u64 {
	let ranges = BTreeMap::from_iter(sanitize_range(ranges));
	let mut freshes = 0;

	for &item in items {
		if let Some((_, &end)) = ranges.range(..=item).last()
			&& item < end
		{
			freshes += 1;
		}
	}

	freshes
}

fn part2(ranges: &[(u64, u64)]) -> u64 {
	let mut count = 0;
	let ranges = sanitize_range(ranges);

	for (start, end) in ranges {
		count += end - start;
	}

	count
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let (left, right) = stdin.split_once("\n\n").unwrap();

	let ranges: Box<[(u64, u64)]> = left
		.split_ascii_whitespace()
		.filter_map(|word| {
			let (start, end) = word.split_once('-')?;
			Some((start.parse().ok()?, end.parse().ok()?))
		})
		.collect();

	let items: Box<[u64]> = right
		.split_ascii_whitespace()
		.flat_map(str::parse)
		.collect();

	println!("part1: {}", part1(&ranges, &items));
	println!("part2: {}", part2(&ranges));
}
