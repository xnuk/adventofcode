use std::{io, ops};

#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
struct MainboardIndex(usize);

impl MainboardIndex {
	const fn row(&self, width: usize) -> usize {
		self.0 / width
	}

	const fn col(&self, width: usize) -> usize {
		self.0 % width
	}
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Nearby {
	Open,
	Block,
	Undefined,
}

fn remove_unordered<T>(
	arr: &mut Vec<T>,
	mut remove_if: impl FnMut(&T) -> bool,
) {
	let mut i = 0usize;
	while let Some(x) = arr.get(i) {
		if remove_if(x) {
			arr.swap_remove(i);
		} else {
			i += 1;
		}
	}
}

const OPENS: [[u8; 3]; 4] = [*b"-7J", *b"|LJ", *b"-FL", *b"|F7"];

fn nearby_candidates(nearby: [Nearby; 4]) -> Vec<u8> {
	let mut result = b"|-F7LJ".to_vec();

	for (near, open) in nearby.into_iter().zip(OPENS) {
		match near {
			Nearby::Undefined => continue,
			Nearby::Block => {
				remove_unordered(&mut result, |x| open.contains(x))
			}
			Nearby::Open => {
				remove_unordered(&mut result, |x| !open.contains(x))
			}
		}
	}

	if result.is_empty() {
		vec![b'#']
	} else {
		result
	}
}

#[test]
fn test_nearby() {
	use Nearby::*;

	let z = nearby_candidates([Block, Block, Undefined, Undefined]);
	assert_eq!(str::from_utf8(&z).unwrap(), "F");
}

struct Mainboard {
	max_loop_len: usize,
	width: usize,
	inner: Box<[u8]>,
}

impl Mainboard {
	const fn height(&self) -> usize {
		self.inner.len() / self.width
	}

	fn from_str(input: &str) -> Self {
		let mut width = 0;
		let mut mainboard = Vec::new();
		for line in input.split_ascii_whitespace() {
			let bytes = line.as_bytes();
			if width == 0 {
				width = bytes.len();
			}
			mainboard.extend_from_slice(bytes);
		}

		let max_loop_len = mainboard.iter().filter(|&&x| x != b'#').count();

		Self {
			max_loop_len,
			width,
			inner: mainboard.into_boxed_slice(),
		}
	}

	fn indices<'a>(&self) -> impl Iterator<Item = MainboardIndex> + use<'a> {
		(0..self.inner.len()).map(MainboardIndex)
	}

	fn left(&self, index: MainboardIndex) -> Option<(MainboardIndex, u8)> {
		if index.col(self.width) == 0 {
			None
		} else {
			let i = MainboardIndex(index.0 - 1);
			Some((i, self[i]))
		}
	}

	fn up(&self, index: MainboardIndex) -> Option<(MainboardIndex, u8)> {
		if index.row(self.width) == 0 {
			None
		} else {
			let i = MainboardIndex(index.0 - self.width);
			Some((i, self[i]))
		}
	}

	fn right(&self, index: MainboardIndex) -> Option<(MainboardIndex, u8)> {
		if index.col(self.width) + 1 >= self.width {
			None
		} else {
			let i = MainboardIndex(index.0 + 1);
			Some((i, self[i]))
		}
	}

	fn down(&self, index: MainboardIndex) -> Option<(MainboardIndex, u8)> {
		if index.row(self.width) + 1 >= self.height() {
			None
		} else {
			let i = MainboardIndex(index.0 + self.width);
			Some((i, self[i]))
		}
	}

	fn nearby(&self, index: MainboardIndex) -> [Nearby; 4] {
		let mut result = [Nearby::Block; 4];
		let funcs = [Self::left, Self::up, Self::right, Self::down];
		for (i, func) in funcs.into_iter().enumerate() {
			result[i] = if let Some((_, ch)) = func(self, index) {
				if ch == b'.' {
					Nearby::Undefined
				} else if OPENS[(i + 2) % 4].contains(&ch) {
					Nearby::Open
				} else {
					Nearby::Block
				}
			} else {
				Nearby::Block
			};
		}

		result
	}

	fn candidates(&self, index: MainboardIndex) -> Vec<u8> {
		let ch = self[index];
		if ch != b'.' {
			return vec![ch];
		}

		nearby_candidates(self.nearby(index))
	}

	fn lines(&self) -> impl Iterator<Item = &str> {
		self.inner
			.chunks(self.width)
			.map(|xs| str::from_utf8(xs).unwrap())
	}

	fn calculate(&self) -> u64 {
		let width = self.width;
		let mut microseconds = 0u64;

		for i in self.indices() {
			let base = match self[i] {
				b'|' => 2,
				b'-' => 3,
				b'F' => 5,
				b'7' => 7,
				b'L' => 11,
				b'J' => 13,
				_ => continue,
			};

			let position_factor =
				1 + i.row(width) as u64 + i.col(width) as u64 * 1000;

			microseconds += base * position_factor;
		}

		microseconds
	}

	fn deduce_part1(&mut self) {
		let mut changed = true;
		while changed {
			changed = false;

			for i in self.indices() {
				let cand = self.candidates(i);
				if cand.len() == 1 && self[i] != cand[0] {
					self[i] = cand[0];
					changed = true;
				}
			}
		}
	}

	fn loop_len(&self, first: MainboardIndex) -> Option<usize> {
		let nearby_open = self
			.nearby(first)
			.iter()
			.filter(|&&x| x == Nearby::Open)
			.count();
		if nearby_open != 2 {
			return None;
		}

		let directions = [Self::left, Self::up, Self::right, Self::down];
		let ways = [
			(b'|', 1, 3),
			(b'-', 0, 2),
			(b'F', 2, 3),
			(b'7', 0, 3),
			(b'L', 1, 2),
			(b'J', 0, 1),
		];

		let mut before = None;
		let mut current = first;
		let mut len = 0;

		loop {
			let ch = self[current];
			if ch == b'.' || ch == b'#' {
				return None;
			}

			len += 1;

			let &(_, way1, way2) = ways.iter().find(|&&(c, _, _)| c == ch)?;
			let (dir1, dir1_ch) = directions[way1](self, current)?;
			let (dir2, dir2_ch) = directions[way2](self, current)?;

			if dir1_ch == b'.'
				|| dir1_ch == b'#'
				|| dir2_ch == b'.'
				|| dir2_ch == b'#'
			{
				return None;
			}

			let next = if Some(dir1) == before { dir2 } else { dir1 };
			before = Some(current);
			current = next;

			if first == current {
				break;
			}
		}

		Some(len)
	}

	fn try_deduce(
		&mut self,
		index: MainboardIndex,
		ch: u8,
	) -> Option<Vec<(MainboardIndex, u8)>> {
		let mut history = Vec::new();

		self[index] = ch;
		history.push((index, ch));
		if let Some(len) = self.loop_len(index) {
			if len == self.max_loop_len {
				return Some(Vec::new());
			} else {
				self[index] = b'.';
				return None;
			}
		}

		let mut stack = vec![index];
		let directions = [Self::left, Self::up, Self::right, Self::down];
		let mut failed = false;

		'outer: while let Some(base_index) = stack.pop() {
			for direction in directions {
				if let Some((i, ch)) = direction(self, base_index)
					&& ch == b'.'
				{
					let cand = self.candidates(i);
					if cand.len() == 1 {
						let ch = cand[0];
						if ch == b'#' {
							failed = true;
							break 'outer;
						} else if ch != b'.' {
							self[i] = ch;
							history.push((i, ch));
							if let Some(len) = self.loop_len(i) {
								if len == self.max_loop_len {
									return Some(Vec::new());
								} else {
									failed = true;
									break 'outer;
								}
							}
						}
					}
				}
			}
		}

		for &(index, _) in &history {
			self[index] = b'.';
		}

		if failed {
			return None;
		}

		Some(history)
	}
}

impl ops::Index<MainboardIndex> for Mainboard {
	type Output = u8;
	fn index(&self, index: MainboardIndex) -> &u8 {
		&self.inner[index.0]
	}
}

impl ops::IndexMut<MainboardIndex> for Mainboard {
	fn index_mut(&mut self, index: MainboardIndex) -> &mut u8 {
		&mut self.inner[index.0]
	}
}

fn part1(input: &str) -> u64 {
	let mut mainboard = Mainboard::from_str(input);
	mainboard.deduce_part1();

	mainboard.calculate()
}

fn part2(input: &str) -> u64 {
	let mut mainboard = Mainboard::from_str(input);
	mainboard.deduce_part1();

	let mut changed = true;
	'outer: while changed {
		changed = false;
		for index in mainboard.indices() {
			if mainboard[index] != b'.' {
				continue;
			}

			let cands = mainboard.candidates(index);
			if cands.len() == 1 && cands[0] != b'.' {
				mainboard[index] = cands[0];
				changed = true;
				continue;
			}

			let mut changes = Vec::new();

			for cand in cands {
				if let Some(change) = mainboard.try_deduce(index, cand) {
					if change.is_empty() {
						break 'outer;
					}

					changes.push(change);
				}
			}

			if changes.len() == 1 {
				for &(i, ch) in &changes[0] {
					mainboard[i] = ch;
				}
				changed = true;
			}
		}
	}

	mainboard.calculate()
}

/*

F-7#F7
L7...|
FJ.JFJ
L7.7..
FJ....
L-J#LJ

*/

#[cfg(test)]
const TC_PART1: &str = "

290521
...#..
......
F...F.
L..7..
......
...#..

50104
F-7
|#|
L-J

1853455
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........

";

#[cfg(test)]
const TC_PART2: &str = "

662985
F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ

2663193
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........

";

#[cfg(test)]
fn run_tc(tc: &str, func: fn(&str) -> u64) {
	for case in tc.trim().split("\n\n") {
		let (expected, input) = case.trim().split_once('\n').unwrap();
		let expected = expected.trim().parse().unwrap();
		assert_eq!(func(input), expected);
	}
}

#[test]
fn test_part1() {
	run_tc(TC_PART1, part1);
}

#[test]
fn test_part2() {
	run_tc(TC_PART2, part2);
}

fn main() {
	let input = io::read_to_string(io::stdin()).unwrap();

	let p1 = part1(&input);
	println!("part 1: {p1}");

	let p2 = part2(&input);
	println!("part 2: {p2}");
}
