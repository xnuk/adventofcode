use std::io;

const fn area(a: &[u32; 2], b: &[u32; 2]) -> u64 {
	let w = a[0].abs_diff(b[0]) as u64 + 1;
	let h = a[1].abs_diff(b[1]) as u64 + 1;
	w * h
}

fn part1(input: &[[u32; 2]]) -> u64 {
	let mut max = 0;
	for (i, a) in input.iter().enumerate() {
		for b in &input[(i + 1)..] {
			max = area(a, b).max(max);
		}
	}
	max
}

fn part2(input: &[[u32; 2]]) -> u64 {
	let len = input.len();
	let lines = {
		let mut lines = Vec::with_capacity(len);
		for i in 0..len {
			let a = input[i];
			let b = input[(i + 1) % len];
			lines.push(if a < b { [a, b] } else { [b, a] });
		}
		lines
	};

	let mut max = 0;
	for (i, a) in input.iter().enumerate() {
		for b in &input[(i + 1)..] {
			let min_x = a[0].min(b[0]);
			let max_x = a[0].max(b[0]);
			let min_y = a[1].min(b[1]);
			let max_y = a[1].max(b[1]);

			if min_x == max_x || min_y == max_y {
				// TODO: 골 아파... 그리고 thin rectangle이 정답일 리 없을 거 같음
				continue;
			}

			let mut crossover = false;

			for &line in &lines {
				crossover |= if line[0][0] == line[1][0] {
					let [[x, line_min_y], [_, line_max_y]] = line;
					min_x < x
						&& x < max_x && (min_y < line_min_y && line_min_y < max_y
						|| min_y < line_max_y && line_max_y < max_y
						|| line_min_y <= min_y && max_y <= line_max_y)
				} else {
					let [[line_min_x, y], [line_max_x, _]] = line;
					min_y < y
						&& y < max_y && (min_x < line_min_x && line_min_x < max_x
						|| min_x < line_max_x && line_max_x < max_x
						|| line_min_x <= min_x && max_x <= line_max_x)
				};
				if crossover {
					break;
				}
			}

			if !crossover {
				max = area(a, b).max(max);
			}
		}
	}

	max
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let input: Box<[[u32; 2]]> = stdin
		.split_ascii_whitespace()
		.map_while(|word| {
			let (a, b) = word.split_once(',')?;
			Some([a.parse().ok()?, b.parse().ok()?])
		})
		.collect();

	println!("part1: {}", part1(&input));
	println!("part2: {}", part2(&input));
}
