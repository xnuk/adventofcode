use std::{
	collections::{BTreeMap, BTreeSet},
	io,
};

fn part1(input: &str) -> usize {
	let mut lines = input.trim().split('\n').map(|line| line.as_bytes());

	let start = lines
		.next()
		.unwrap()
		.iter()
		.enumerate()
		.find_map(|(i, &x)| (x == b'S').then_some(i))
		.unwrap();
	let mut beams = BTreeSet::from_iter([start]);

	let mut split_total = 0;
	for line in lines {
		let mut next_beams = BTreeSet::new();
		for beam in beams {
			if line[beam] == b'^' {
				split_total += 1;

				if let Some(left) = beam.checked_sub(1) {
					next_beams.insert(left);
				}
				next_beams.insert(beam + 1);
			} else {
				next_beams.insert(beam);
			}
		}

		beams = next_beams;
	}

	split_total
}

fn part2(input: &str) -> usize {
	let mut lines = input.trim().split('\n').map(|line| line.as_bytes());

	let start = lines
		.next()
		.unwrap()
		.iter()
		.enumerate()
		.find_map(|(i, &x)| (x == b'S').then_some(i))
		.unwrap();
	let mut beams = BTreeMap::new();
	beams.insert(start, 1usize);

	for line in lines {
		let mut next_beams = BTreeMap::new();
		for (beam, beam_count) in beams {
			let beams = if line[beam] == b'^' {
				vec![beam - 1, beam + 1]
			} else {
				vec![beam]
			};

			for beam in beams {
				*next_beams.entry(beam).or_default() += beam_count;
			}
		}

		beams = next_beams;
	}

	beams.values().sum()
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();

	println!("part1: {}", part1(&stdin));
	println!("part2: {}", part2(&stdin));
}
