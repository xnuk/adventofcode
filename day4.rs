use std::{
	collections::{HashMap, HashSet},
	io,
};

fn nearby(r: usize, c: usize) -> Box<[[usize; 2]]> {
	let mut ret = Vec::with_capacity(8);
	let r_1 = r.checked_sub(1);
	let c_1 = c.checked_sub(1);
	if let Some(r_1) = r_1 {
		if let Some(c_1) = c_1 {
			ret.push([r_1, c_1])
		}
		ret.push([r_1, c]);
		ret.push([r_1, c + 1]);
	}
	if let Some(c_1) = c_1 {
		ret.push([r, c_1]);
		ret.push([r + 1, c_1]);
	}
	ret.push([r, c + 1]);
	ret.push([r + 1, c]);
	ret.push([r + 1, c + 1]);

	ret.into_boxed_slice()
}

fn part1(board: &[&[u8]]) -> u64 {
	let mut count = 0;
	for (r, &row) in board.iter().enumerate() {
		for (c, &col) in row.iter().enumerate() {
			if col != b'@' {
				continue;
			}

			let nearby = nearby(r, c);

			let rolls = nearby
				.iter()
				.filter_map(|&[r, c]| {
					let ch = board.get(r)?.get(c)?;
					(*ch == b'@').then_some(())
				})
				.count();
			if rolls < 4 {
				count += 1;
			}
		}
	}
	count
}

fn part2(board: &[&[u8]]) -> usize {
	let mut removed = 0;
	let mut board = {
		let mut new_board = HashMap::new();
		for (r, &row) in board.iter().enumerate() {
			for (c, &col) in row.iter().enumerate() {
				if col != b'@' {
					continue;
				}

				let nearby = nearby(r, c);

				let rolls = nearby
					.iter()
					.filter_map(|&[r, c]| {
						let ch = board.get(r)?.get(c)?;
						(*ch == b'@').then_some(())
					})
					.count();

				new_board.insert([r, c], rolls);
			}
		}
		new_board
	};

	let mut queue: HashSet<[usize; 2]> = board
		.iter()
		.filter_map(|(&key, &value)| (value < 4).then_some(key))
		.collect();

	while !queue.is_empty() {
		let mut next_queue = HashSet::new();
		for key in &queue {
			if board.remove(key).is_none() {
				continue;
			}
			removed += 1;

			let nearby = nearby(key[0], key[1]);
			for pos in nearby {
				if let Some(x) = board.get_mut(&pos) {
					*x -= 1;
					if *x < 4 {
						next_queue.insert(pos);
					}
				}
			}
		}

		queue = next_queue;
	}

	removed
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let input: Box<[&[u8]]> = stdin
		.trim()
		.split('\n')
		.map(|line| line.as_bytes())
		.collect();

	println!("part1: {}", part1(&input));
	println!("part2: {}", part2(&input));
}
