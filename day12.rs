use std::collections::{BinaryHeap, HashMap, VecDeque};
use std::{cmp::Reverse, hash::Hash, io};

#[derive(Debug, Clone)]
struct Mundane(
	// [left_top, left_right, left_bottom, top_right, top_bottom, right_bottom]
	[u64; 6],
);

impl Mundane {
	fn from_map(map: &[u8]) -> Self {
		let mut mundane = [u64::MAX; 6];
		let len = map.len();
		let width = len.isqrt();
		let half = width / 2;
		let left = half * width;
		let top = half;
		let right = half * width + width - 1;
		let bottom = len - width + half;

		if [map[left], map[top], map[right], map[bottom]] != *b"...." {
			return Self(mundane);
		}

		let order = [left, top, right, bottom];
		let mut offset = 0;
		for i in [0, 1, 2] {
			let mut distances = vec![u64::MAX; map.len()];
			let start = order[i];
			let mut queue = VecDeque::new();
			queue.push_back((start, 0));

			while let Some((pos, distance)) = queue.pop_front() {
				if distance >= distances[pos] {
					continue;
				}
				distances[pos] = distance;

				let mut nearby = Vec::with_capacity(4);
				if pos % width > 0 {
					nearby.push(pos - 1);
				}
				if (pos % width) + 1 < width {
					nearby.push(pos + 1);
				}
				if pos >= width {
					nearby.push(pos - width);
				}
				if pos + width < len {
					nearby.push(pos + width);
				}

				for next in nearby {
					if map[next] == b'.' {
						queue.push_back((next, distance + 1));
					}
				}
			}

			for (j, &end) in order[(i + 1)..].iter().enumerate() {
				mundane[offset + j] = distances[end];
			}
			offset += 3 - i;
		}

		Self(mundane)
	}
}

#[derive(Debug)]
struct Room {
	width: u8,
	recursive: Box<[u8]>,
	mundane: Mundane,
}

fn parse(input: &str) -> HashMap<u8, Room> {
	let mut rooms = HashMap::new();

	let mut name = None;
	let mut width = 0u8;
	let mut recursive = Vec::new();
	let mut mundane = Vec::new();

	for line in input.split('\n').chain(["Room \"X\":"]) {
		let line = line.trim();
		if line.is_empty() {
			continue;
		}

		if let Some(line) = line.strip_prefix("Room \"") {
			let square = width as usize * width as usize;

			if let Some(name) = name.take()
				&& width > 0
				&& recursive.len() == square
				&& mundane.len() == square
			{
				rooms.insert(
					name,
					Room {
						width,
						recursive: recursive.into_boxed_slice(),
						mundane: Mundane::from_map(&mundane),
					},
				);
			}

			name = line.bytes().next();
			width = 0;
			recursive = Vec::new();
			mundane = Vec::new();

			continue;
		}

		if width == 0 {
			width = line.len() as u8;
		}

		if line.bytes().all(|ch| ch == b'#' || ch == b'.') {
			mundane.extend_from_slice(line.as_bytes());
		} else {
			recursive.extend_from_slice(line.as_bytes());
		}
	}

	rooms
}

fn find_distances<T: Eq + Ord + Hash + Clone>(
	start: T,
	mut next: impl FnMut(&T) -> Vec<(T, u64)>,
) -> HashMap<T, u64> {
	let mut queue = BinaryHeap::new();
	queue.push((Reverse(0u64), start.clone()));

	let mut costs = HashMap::new();
	costs.insert(start, 0u64);

	while let Some((_, position)) = queue.pop() {
		let current_cost = *costs.get(&position).unwrap();
		for (pos, next_cost) in next(&position) {
			let cost = costs.entry(pos.clone()).or_insert(u64::MAX);
			let new_cost = current_cost + next_cost;
			if new_cost < *cost {
				*cost = new_cost;
				queue.push((Reverse(new_cost), pos));
			}
		}
	}

	costs
}

const LEFT: usize = 0;
const UP: usize = 1;
const RIGHT: usize = 2;
const DOWN: usize = 3;

fn step0(rooms: &HashMap<u8, Room>) -> HashMap<u8, Mundane> {
	rooms.iter().map(|(&k, v)| (k, v.mundane.clone())).collect()
}

fn step(
	rooms: &HashMap<u8, Room>,
	state: &HashMap<u8, Mundane>,
) -> HashMap<u8, Mundane> {
	let mut next_state = HashMap::with_capacity(rooms.len());
	for (&name, room) in rooms {
		let width = room.width as usize;
		let half = width / 2;

		let next = |&current: &usize| -> Vec<(usize, u64)> {
			let i = current / 4;
			let mundane = state.get(&room.recursive[i]).unwrap();
			let r = i / width;
			let c = i % width;
			let none = (usize::MAX, u64::MAX);

			let distances = match current % 4 {
				LEFT => [
					if c > 0 {
						((i - 1) * 4 + RIGHT, 1)
					} else {
						none
					},
					(i * 4 + UP, mundane.0[0]),
					(i * 4 + RIGHT, mundane.0[1]),
					(i * 4 + DOWN, mundane.0[2]),
				],
				UP => [
					(i * 4 + LEFT, mundane.0[0]),
					if r > 0 {
						((i - width) * 4 + DOWN, 1)
					} else {
						none
					},
					(i * 4 + RIGHT, mundane.0[3]),
					(i * 4 + DOWN, mundane.0[4]),
				],
				RIGHT => [
					(i * 4 + LEFT, mundane.0[1]),
					(i * 4 + UP, mundane.0[3]),
					if c + 1 < width {
						((i + 1) * 4 + LEFT, 1)
					} else {
						none
					},
					(i * 4 + DOWN, mundane.0[5]),
				],
				DOWN => [
					(i * 4 + LEFT, mundane.0[2]),
					(i * 4 + UP, mundane.0[4]),
					(i * 4 + RIGHT, mundane.0[5]),
					if r + 1 < width {
						((i + width) * 4 + UP, 1)
					} else {
						none
					},
				],
				_ => unreachable!(),
			};

			distances
				.into_iter()
				.filter(|&(_, dist)| dist < u64::MAX)
				.collect()
		};

		let centers = [
			half * width * 4 + LEFT,
			half * 4 + UP,
			(half * width + width - 1) * 4 + RIGHT,
			((width - 1) * width + half) * 4 + DOWN,
		];

		let mut mundane = Mundane([u64::MAX; 6]);
		let mut offset = 0;

		for i in [0, 1, 2] {
			let distances = find_distances(centers[i], next);
			for end in &centers[(i + 1)..] {
				mundane.0[offset] =
					distances.get(end).copied().unwrap_or(u64::MAX);
				offset += 1;
			}
		}

		next_state.insert(name, mundane);
	}

	next_state
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let parsed = parse(&stdin);

	let mut state = step0(&parsed);
	for level in 0..9 {
		state = step(&parsed, &state);
		let t = state.get(&b'T').unwrap().0[1];
		println!("expansion level {level}: {t}");
	}
}
