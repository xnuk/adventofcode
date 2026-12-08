use std::io;

fn part1(seed: &str, start: u16, length: u16) -> String {
	solve(seed, start as _, length)
}

fn part2(seed: &str, start: u16, length: u16) -> String {
	solve(seed, 100000000000000u64 + start as u64, length)
}

fn solve(seed: &str, start: u64, length: u16) -> String {
	let mut result = Vec::with_capacity(length as _);

	for i in 0..(length as u64) {
		result.push(get_char(seed.as_bytes(), start - 1 + i));
	}

	String::from_utf8(result).unwrap()
}

fn get_char(seed: &[u8], mut offset: u64) -> u8 {
	let seed_len = seed.len() as u64;

	while offset >= seed_len {
		// T(N) = L + N * (N+1) / 2
		// T(N-1) <= offset < T(N)
		// => (z - 1) / 2 < N <= (z + 1) / 2 where z = sqrt(1 + 8 * (offset - L))
		let z = (((offset - seed_len) * 8 + 1) as f64).sqrt();
		let n = ((z - 1.0) / 2.0).floor() as u64 + 1;

		let t = if n == 0 { 0 } else { n * (n - 1) / 2 };
		let j = offset - t - seed_len;

		// reversed index: (n-1)..=(2n-2)
		offset = 2 * n - 2 - j;
	}

	seed[offset as usize]
}

#[test]
fn test() {
	assert_eq!(part1("abcde", 60, 8), "dceacbed");
	assert_eq!(part2("abcde", 60, 8), "edebcaac");
}

fn main() {
	let mut line = String::with_capacity(32);
	let stdin = io::stdin();

	let mut seed = String::new();
	let mut start = 0u16;
	let mut length = 0u16;

	for _ in 0..3 {
		stdin.read_line(&mut line).unwrap();
		let l = line.trim();

		if let Some(s) = l.strip_prefix("Seed: ") {
			seed = s.trim().to_owned();
		} else if let Some(s) = l.strip_prefix("Password start: ") {
			start = s.trim().parse().unwrap();
		} else if let Some(s) = l.strip_prefix("Password length: ") {
			length = s.trim().parse().unwrap();
		}

		line.clear();
	}

	let p1 = part1(&seed, start, length);
	println!("part 1: {p1}");
	let p2 = part2(&seed, start, length);
	println!("part 2: {p2}");
}
