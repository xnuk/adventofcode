use std::io;

fn part1(input: &str) -> u64 {
	let input: Box<[Box<[&str]>]> = input
		.trim()
		.split('\n')
		.map(|line| line.split_ascii_whitespace().collect())
		.collect();

	let len = input.len();
	let mut total = 0;

	for i in 0..input[0].len() {
		let op = input[len - 1][i].as_bytes()[0];
		let mut calc = if op == b'*' { 1 } else { 0 };
		for j in 0..(len - 1) {
			let x: u64 = input[j][i].parse().unwrap();
			calc = if op == b'*' { calc * x } else { calc + x };
		}
		total += calc;
	}

	total
}

fn part2(input: &str) -> u64 {
	let input: Box<[_]> = input
		.trim()
		.split('\n')
		.map(|line| line.as_bytes())
		.collect();

	let len = input.len();

	let mut total = 0;
	let mut chunks = Vec::<u64>::new();
	for i in (0..input[0].len()).rev() {
		let mut buf = Vec::with_capacity(len - 1);
		for j in 0..(len - 1) {
			buf.push(input[j][i]);
		}

		let s = str::from_utf8(&buf).unwrap().trim();
		if s.is_empty() {
			continue;
		}

		chunks.push(s.parse().unwrap());
		let op = input[len - 1].get(i).copied().unwrap_or(b' ');
		if op == b' ' {
			continue;
		}
		if op == b'*' {
			let mut z = 1;
			for &x in &chunks {
				z *= x;
			}
			total += z;
		} else {
			total += chunks.iter().sum::<u64>();
		}
		chunks.clear();
	}

	total
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();

	println!("part1: {}", part1(&stdin));
	println!("part2: {}", part2(&stdin));
}
