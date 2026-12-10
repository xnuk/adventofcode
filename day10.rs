use std::collections::{BinaryHeap, HashMap, VecDeque};
use std::{cmp::Reverse, hash::Hash, io};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Object {
	Crystal,
	Path,
}

#[derive(Debug)]
struct Region {
	width: usize,
	robot: usize,
	shelter: usize,
	map: Box<[Object]>,
}

impl Region {
	fn nearby(&self, position: usize) -> [Option<usize>; 4] {
		let width = self.width;
		let map_len = self.map.len();
		let col = position % width;

		let mut result = [
			position.checked_sub(width),
			(position + width < map_len).then_some(position + width),
			(col > 0).then(|| position - 1),
			(col + 1 < width).then_some(position + 1),
		];

		for pos in &mut result {
			if let Some(p) = *pos
				&& self.map[p] == Object::Crystal
			{
				*pos = None;
			}
		}

		result
	}

	fn distances_from_shelter(&self) -> Box<[u16]> {
		let mut distances = vec![u16::MAX; self.map.len()].into_boxed_slice();
		let mut queue = VecDeque::new();
		queue.push_back((self.shelter, 0u16));

		while let Some((current, distance)) = queue.pop_front() {
			if distances[current] < distance {
				continue;
			}
			distances[current] = distance;
			for next in self.nearby(current).into_iter().flatten() {
				if distance + 1 < distances[next] {
					queue.push_back((next, distance + 1));
				}
			}
		}

		distances
	}
}

fn parse(input: &str) -> Vec<Vec<Region>> {
	let mut result = Vec::new();
	let mut cached: Option<Vec<&[u8]>> = None;

	for line in input.split('\n') {
		let line = line.trim();
		if line.is_empty() {
			continue;
		}
		if line.bytes().all(|ch| ch == b'#') {
			if let Some(cached) = cached.take() {
				if cached.is_empty() {
					continue;
				}

				let mut walls = vec![true; cached[0].len()];
				for cached_line in &cached {
					for (&ch, slot) in cached_line.iter().zip(&mut walls) {
						*slot &= ch == b'#';
					}
				}

				let wall_indices: Box<[usize]> = walls
					.iter()
					.enumerate()
					.filter_map(|(i, slot)| slot.then_some(i))
					.collect();

				let mut row = Vec::new();
				for &[start, end] in wall_indices.array_windows() {
					let range = (start + 1)..end;
					let width = range.len();
					let mut map = Vec::new();
					let mut robot = None;
					let mut shelter = None;

					for cached_line in &cached {
						for &ch in &cached_line[range.clone()] {
							let i = map.len();
							match ch {
								b'@' => {
									robot = Some(i);
									map.push(Object::Path);
								}
								b'S' => {
									shelter = Some(i);
									map.push(Object::Path);
								}
								b'.' => map.push(Object::Path),
								b'#' => map.push(Object::Crystal),
								_ => unreachable!(),
							}
						}
					}

					let (Some(robot), Some(shelter)) = (robot, shelter) else {
						continue;
					};

					row.push(Region {
						width,
						robot,
						shelter,
						map: map.into_boxed_slice(),
					});
				}

				result.push(row);
			} else {
				cached = Some(Vec::new())
			}
		} else if let Some(cached) = &mut cached {
			cached.push(line.as_bytes());
		}
	}

	result
}

fn fewest_instruction<T: Eq + Ord + Hash + Clone>(
	start: T,
	end: T,
	mut next: impl FnMut(&T) -> Vec<T>,
	mut heuristic: impl FnMut(&T) -> u16,
) -> u16 {
	let mut queue = BinaryHeap::new();
	queue.push((Reverse(0u16), start.clone()));

	let mut costs = HashMap::new();
	costs.insert(start, 0u16);

	while let Some((Reverse(cost), position)) = queue.pop() {
		if position == end {
			return cost;
		}

		let new_cost = *costs.get(&position).unwrap() + 1;
		for pos in next(&position) {
			let cost = costs.entry(pos.clone()).or_insert(u16::MAX);
			if new_cost < *cost {
				*cost = new_cost;
				queue.push((Reverse(new_cost + heuristic(&pos)), pos));
			}
		}
	}

	u16::MAX
}

fn part1(input: &[Vec<Region>]) -> u64 {
	let mut product = 1u64;
	for row in input {
		let mut sum = 0u16;
		for region in row {
			sum += fewest_instruction(
				region.robot,
				region.shelter,
				|&current| {
					region.nearby(current).into_iter().flatten().collect()
				},
				|_| 0,
			);
		}
		product *= sum as u64;
	}

	product
}

fn part2(input: &[Vec<Region>]) -> u64 {
	let mut product = 1u64;
	for row in input {
		let start: Box<[usize]> =
			row.iter().map(|region| region.robot).collect();
		let end: Box<[usize]> =
			row.iter().map(|region| region.shelter).collect();
		let region_distances: Box<[_]> = row
			.iter()
			.map(|region| region.distances_from_shelter())
			.collect();

		product *= fewest_instruction(
			start,
			end,
			|current| {
				let mut result: Vec<Vec<usize>> =
					(0..4).map(|_| Vec::with_capacity(current.len())).collect();

				for (region, &pos) in row.iter().zip(current) {
					for (next, slot) in
						region.nearby(pos).into_iter().zip(&mut result)
					{
						slot.push(next.unwrap_or(pos));
					}
				}
				result
					.into_iter()
					.map(|v| v.into_boxed_slice())
					.filter(|v| v != current)
					.collect::<Vec<_>>()
			},
			|current| {
				region_distances
					.iter()
					.zip(current)
					.map(|(distances, &robot)| distances[robot])
					.max()
					.unwrap()
			},
		) as u64;
	}

	product
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let parsed = parse(&stdin);

	println!("part 1: {}", part1(&parsed));
	println!("part 2: {}", part2(&parsed));
}
