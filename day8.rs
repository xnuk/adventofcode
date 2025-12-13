use std::{
	cmp,
	collections::{BTreeMap, BTreeSet, HashMap, HashSet},
	io,
};

#[repr(transparent)]
#[derive(PartialEq)]
struct OrderedDouble(f64);

impl cmp::Eq for OrderedDouble {}

impl cmp::Ord for OrderedDouble {
	fn cmp(&self, other: &Self) -> cmp::Ordering {
		self.0.total_cmp(&other.0)
	}
}

impl cmp::PartialOrd for OrderedDouble {
	fn partial_cmp(&self, other: &Self) -> Option<cmp::Ordering> {
		Some(self.cmp(other))
	}
}

fn distance(a: &[u32; 3], b: &[u32; 3]) -> f64 {
	let x = a[0].abs_diff(b[0]);
	let y = a[1].abs_diff(b[1]);
	let z = a[2].abs_diff(b[2]);
	let square =
		x as u64 * x as u64 + y as u64 * y as u64 + z as u64 * z as u64;

	(square as f64).sqrt()
}

#[derive(Debug, Clone)]
struct UnionFind {
	inner: Vec<usize>,
}

impl UnionFind {
	fn new(n: u32) -> Self {
		Self {
			inner: (0..=(n as usize)).collect(),
		}
	}

	fn parent(&mut self, x: usize) -> usize {
		let mut x = x;
		while self.inner[x] != x {
			let p = self.inner[self.inner[x]];
			self.inner[x] = p;
			x = p;
		}
		x
	}

	fn is_same_parent(&mut self, x: usize, y: usize) -> bool {
		self.parent(x) == self.parent(y)
	}

	fn union(&mut self, x: usize, y: usize) -> bool {
		let x = self.parent(x);
		let y = self.parent(y);

		if x < y {
			self.inner[y] = x;
		} else {
			self.inner[x] = y;
		}
		x != y
	}
}

fn sorted_pairs(input: &[[u32; 3]]) -> Vec<[u32; 2]> {
	let mut pairs = Vec::with_capacity(input.len() * (input.len() - 1) / 2);
	let len = input.len();
	for i in 0..len {
		for j in (i + 1)..len {
			pairs.push([i as u32, j as u32]);
		}
	}

	pairs.sort_unstable_by_key(|&[i, j]| {
		OrderedDouble(distance(&input[i as usize], &input[j as usize]))
	});

	pairs
}

fn part1(input: &[[u32; 3]], sorted_pairs: &[[u32; 2]]) -> u64 {
	let len = input.len();
	let mut uf = UnionFind::new(len as u32);

	let mut count = 0;
	for &[i, j] in sorted_pairs {
		uf.union(i as usize, j as usize);
		count += 1;
		if count >= 1000 {
			break;
		}
	}

	let mut circuits = HashMap::<usize, u32>::new();
	for i in 0..len {
		*circuits.entry(uf.parent(i)).or_default() += 1;
	}

	let mut ret = 1u64;
	let set = BTreeSet::from_iter(circuits.into_values());
	for x in set.into_iter().rev().take(3) {
		ret *= x as u64;
	}

	ret
}

fn part2(input: &[[u32; 3]], sorted_pairs: &[[u32; 2]]) -> u64 {
	let len = input.len();
	let mut uf = UnionFind::new(len as u32);

	// maximum: len - 1
	let mut join_count = 0;
	let mut last = [0, 0];

	for &[i, j] in sorted_pairs {
		if uf.union(i as usize, j as usize) {
			join_count += 1;

			// is last connection
			if join_count + 1 == len {
				last = [i, j];
				break;
			}
		}
	}

	let x1 = input[last[0] as usize][0] as u64;
	let x2 = input[last[1] as usize][0] as u64;

	x1 * x2
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let input: Box<[[u32; 3]]> = stdin
		.trim()
		.split('\n')
		.map_while(|line| {
			let (a, rest) = line.split_once(',')?;
			let (b, c) = rest.split_once(',')?;
			Some([a.parse().ok()?, b.parse().ok()?, c.parse().ok()?])
		})
		.collect();

	// this take a while
	let sorted_pairs = sorted_pairs(&input);

	println!("part1: {}", part1(&input, &sorted_pairs));
	println!("part2: {}", part2(&input, &sorted_pairs));
}
