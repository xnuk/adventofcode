// day 10

use std::io;

#[derive(Debug)]
struct Manual {
	light: u16,
	buttons: Box<[u16]>,
	joltage: Box<[u16]>,
}

impl Manual {
	fn parse(line: &str) -> Option<Self> {
		let mut words = line.split_ascii_whitespace();

		let light = words
			.next()?
			.strip_prefix('[')?
			.strip_suffix(']')?
			.bytes()
			.enumerate()
			.fold(
				0,
				|acc, (i, ch)| if ch == b'#' { acc | (1 << i) } else { acc },
			);

		let joltage = words
			.next_back()?
			.strip_prefix('{')?
			.strip_suffix('}')?
			.split(',')
			.flat_map(str::parse)
			.collect();

		let buttons = words
			.filter_map(|word| {
				let x = word
					.strip_prefix('(')?
					.strip_suffix(')')?
					.split(',')
					.flat_map(str::parse)
					.fold(0, |acc, i: u8| acc | (1 << i));
				Some(x)
			})
			.collect();

		Some(Self {
			light,
			buttons,
			joltage,
		})
	}
}

fn ones(x: u16) -> u8 {
	let mut ret = 0;
	for i in 0u8..16 {
		if x & (1 << i) > 0 {
			ret += 1;
		}
	}
	ret
}

fn part1(manuals: &[Manual]) -> u64 {
	let mut sum = 0;
	for manual in manuals {
		if manual.light == 0 {
			return 0;
		}

		let mut min = u8::MAX;
		let buttons_len = manual.buttons.len();
		for bits in 1..(1 << buttons_len) {
			let mut z = 0;
			let mut bit_count = 0;
			for i in 0..buttons_len {
				if bits & (1 << i) > 0 {
					z ^= manual.buttons[i];
					bit_count += 1;
				}
			}
			if z == manual.light {
				min = min.min(bit_count);
			}
		}

		sum += min as u64;
	}
	sum
}

fn part2_legacy(manuals: &[Manual]) -> u64 {
	fn apply_joltage(bits: u16, joltage: &[u16]) -> Box<[u16]> {
		let mut ret = joltage.to_vec().into_boxed_slice();
		for (i, x) in ret.iter_mut().enumerate() {
			if bits & (1 << i) > 0 {
				*x += 1;
			}
		}
		ret
	}

	let mut sum = 0;
	for manual in manuals {
		let Manual {
			buttons, joltage, ..
		} = manual;
		let mut buttons = buttons.clone();
		buttons.sort_unstable_by_key(|&button| ones(button));

		let zeros = vec![0; joltage.len()].into_boxed_slice();
		if joltage == &zeros {
			continue;
		}

		let mut stack = Vec::with_capacity(512);
		stack.push((0u32, zeros));

		'a: while let Some((count, state)) = stack.pop() {
			let count = count + 1;
			for &button in &buttons {
				let next = apply_joltage(button, &state);
				let exceeds = joltage.iter().zip(&next).any(|(j, n)| j < n);
				if exceeds {
					continue;
				}
				if joltage == &next {
					sum += count as u64;
					break 'a;
				}
				stack.push((count, next));
			}
			println!("{stack:?}");
		}
	}
	sum
}

fn part2(manuals: &[Manual]) -> u64 {
	use microlp::{ComparisonOp, OptimizationDirection, Problem};

	let mut sum = 0;

	for manual in manuals {
		let Manual {
			buttons, joltage, ..
		} = manual;
		let mut problem = Problem::new(OptimizationDirection::Minimize);

		let button_len = buttons.len();
		let mut xs = Vec::with_capacity(button_len);
		for _ in 0..button_len {
			xs.push(problem.add_integer_var(1.0, (0, i32::MAX)));
		}

		for (i, &jolt) in joltage.iter().enumerate() {
			let mut sum = Vec::with_capacity(button_len);
			for (&x, button) in xs.iter().zip(buttons) {
				if button & (1 << i) > 0 {
					sum.push((x, 1.0));
				}
			}
			problem.add_constraint(&sum, ComparisonOp::Eq, jolt as _);
		}

		let solution = problem.solve().unwrap();
		sum += solution.objective().round() as u64;
	}

	sum
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let input: Box<[Manual]> =
		stdin.trim().split('\n').map_while(Manual::parse).collect();

	println!("part1: {}", part1(&input));
	println!("part2: {}", part2(&input));
}
