use std::io;

#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Direction {
	Left,
	Right,
}

fn part1(moves: &[(Direction, u32)]) -> usize {
	let mut dial = 50i32;
	let mut count = 0;
	for &(direction, num) in moves {
		if num == 0 {
			continue;
		}
		dial = match direction {
			Direction::Right => dial + num as i32,
			Direction::Left => dial - num as i32,
		}
		.rem_euclid(100);
		if dial == 0 {
			count += 1;
		}
	}
	count
}

fn part2(moves: &[(Direction, u32)]) -> usize {
	let mut dial = 50;
	let mut count = 0;
	for &(direction, num) in moves {
		if num == 0 {
			continue;
		}

		dial = match direction {
			Direction::Right => {
				let x = dial + num as i32;
				count += (x / 100) as usize;
				x
			}
			Direction::Left => {
				let x = dial - num as i32;
				// x >= 1 => 0
				// x == 0 => 1     if dial > 0 else 0
				// x == -1 => 1    if dial > 0 else 0
				// x == -100 => 2  if dial > 0 else 1
				// x == -101 => 2  if dial > 0 else 1
				count += ((x - if dial == 0 { 0 } else { 100 }) / 100)
					.unsigned_abs() as usize;
				x
			}
		}
		.rem_euclid(100);
	}
	count
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let moves: Box<_> = stdin
		.split_ascii_whitespace()
		.map_while(|line| {
			let direction = match line.as_bytes().first()? {
				b'L' => Direction::Left,
				b'R' => Direction::Right,
				_ => return None,
			};
			let num: u32 = line.get(1..)?.parse().ok()?;
			Some((direction, num))
		})
		.collect();
	println!("part1: {}", part1(&moves));
	println!("part2: {}", part2(&moves));
}
