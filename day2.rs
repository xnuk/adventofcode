use std::{collections::HashSet, io::stdin};

fn part1_find(mut start: u64, mut end: u64) -> u64 {
	let mut sum = 0;

	let start_ilog10 = start.checked_ilog10().unwrap_or(0);
	if start_ilog10.is_multiple_of(2) {
		start = 10u64.pow(start_ilog10 + 1);
	}

	let end_ilog10 = end.checked_ilog10().unwrap_or(0);
	if end_ilog10.is_multiple_of(2) {
		end = 10u64.pow(end_ilog10) - 1;
	}
	let range = start..=end;
	if start > end {
		return sum;
	}

	let mut base = 10u64.pow(start.ilog10().div_ceil(2));
	let mut num = {
		let upper = start / base;
		let lower = start % base;
		if upper >= lower { upper } else { upper + 1 }
	};
	if num >= base {
		base *= 10;
	}

	loop {
		let twice = num * base + num;
		if range.contains(&twice) {
			sum += twice;
		} else {
			break;
		}
		num += 1;
		if num >= base {
			base *= 10;
		}
	}
	sum
}

fn part1(input: &str) -> u64 {
	let mut sum = 0;
	for id in input.trim().split(',') {
		let Some((start, end)) = id.split_once('-') else {
			continue;
		};

		let start: u64 = start.parse().unwrap();
		let end: u64 = end.parse().unwrap();

		sum += part1_find(start, end);
	}
	sum
}

fn part2_find(mut start: u64, end: u64) -> u64 {
	if start == 0 {
		start = 11;
	}
	if start > end {
		return 0;
	}

	let mut nums = HashSet::<u64>::new();
	let min_digits = start.ilog10() + 1;
	let max_digits = end.ilog10() + 1;

	for digit_len in min_digits..=max_digits {
		for i in 1..=(digit_len / 2) {
			if !digit_len.is_multiple_of(i) {
				continue;
			}
			let tits = {
				let mut tits = 1;
				for _ in 0..(digit_len / i - 1) {
					tits = tits * 10u64.pow(i) + 1;
				}
				tits
			};
			let min_digit = if digit_len == min_digits {
				start / 10u64.pow(min_digits - i)
			} else {
				1
			};
			for digit in min_digit..10u64.pow(i) {
				let x = digit * tits;
				if start > x {
					continue;
				}
				if end < x {
					break;
				}
				nums.insert(x);
			}
		}
	}

	nums.into_iter().sum()
}

fn part2(input: &str) -> u64 {
	let mut sum = 0;
	for id in input.trim().split(',') {
		let Some((start, end)) = id.split_once('-') else {
			continue;
		};
		let start: u64 = start.parse().unwrap();
		let end: u64 = end.parse().unwrap();
		sum += part2_find(start, end);
	}
	sum
}

fn main() {
	let mut line = String::with_capacity(512);
	stdin().read_line(&mut line).unwrap();
	let line = line.trim();

	println!("part1: {}", part1(line));
	println!("part2: {}", part2(line));
}
