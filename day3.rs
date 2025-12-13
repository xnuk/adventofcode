use std::io;

fn part1(input: &str) -> u64 {
	let mut sum = 0;
	'outer: for line in input.trim().split('\n') {
		let bank = line.as_bytes();
		for c in (b'0'..=b'9').rev() {
			let Some((i, _)) = bank.iter().enumerate().find(|&(_, &x)| x == c)
			else {
				continue;
			};
			let Some(&d) = bank[(i + 1)..].iter().max() else {
				continue;
			};
			let max = (c - b'0') * 10 + (d - b'0');
			sum += max as u64;

			continue 'outer;
		}
	}
	sum
}

fn twelve(bank: &str) -> u64 {
	let mut bank = bank.as_bytes().to_vec();
	while bank.len() > 12 {
		let mut removed = false;
		for i in 1..bank.len() {
			// is removing `i` is better than `i-1`?
			// else, do actual remove and break

			// 4123 => 1: _123 and 4_23
			// 4123 => 2: 4_23 and 41_3
			// 4123 => 3: 41_3 and 412_
			let before = bank[i]; // i-1 removed
			let after = bank[i - 1]; // i removed
			if before > after {
				bank.remove(i - 1);
				removed = true;
				break;
			}
		}
		if !removed {
			bank.pop();
		}
	}

	str::from_utf8(&bank).unwrap().parse().unwrap()
}

#[test]
fn twelve_test() {
	assert_eq!(twelve("987654321111111"), 987654321111);
	assert_eq!(twelve("811111111111119"), 811111111119);
	assert_eq!(twelve("234234234234278"), 434234234278);
	assert_eq!(twelve("818181911112111"), 888911112111);
}

fn part2(input: &str) -> u64 {
	let mut sum = 0;
	for line in input.trim().split('\n') {
		sum += twelve(line);
	}
	sum
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();

	println!("part1: {}", part1(&stdin));
	println!("part2: {}", part2(&stdin));
}
