use std::{fmt, io};

type Array<T> = Box<[T]>;

#[derive(Clone, Default)]
struct Block([[bool; 3]; 3]);

impl Block {
	fn parse(block_str: &str) -> Option<(u8, Self)> {
		let mut block = [[false; 3]; 3];

		let (index, block_str) = block_str.split_once(':')?;
		let index: u8 = index.trim().parse().ok()?;
		let iter = block_str.trim().split_ascii_whitespace().enumerate();
		for (r, row_str) in iter {
			let row = block.get_mut(r)?;
			for (c, ch) in row_str.bytes().enumerate() {
				let x = row.get_mut(c)?;
				*x = ch == b'#';
			}
		}

		Some((index, Self(block)))
	}

	fn size(&self) -> u8 {
		let mut ret = 0;
		for row in self.0 {
			for x in row {
				if x {
					ret += 1;
				}
			}
		}

		ret
	}
}

impl fmt::Debug for Block {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		let mut z = [*b"..."; 3];
		for (z, s) in z.iter_mut().zip(self.0) {
			for (z, s) in z.iter_mut().zip(s) {
				if s {
					*z = b'#';
				}
			}
		}

		f.debug_list()
			.entry(&str::from_utf8(&z[0]).unwrap())
			.entry(&str::from_utf8(&z[1]).unwrap())
			.entry(&str::from_utf8(&z[2]).unwrap())
			.finish()
	}
}

#[derive(Debug)]
struct Problem {
	blocks: Array<Block>,
	requirements: Array<([u8; 2], Array<u8>)>,
}

impl Problem {
	fn parse(input: &str) -> Option<Self> {
		let (block_str, req_str) = input.trim().rsplit_once("\n\n")?;

		// blocks
		let block_strs: Array<&str> = block_str.trim().split("\n\n").collect();
		let empty = Block::default();
		let mut blocks = vec![empty; block_strs.len()].into_boxed_slice();
		for block_str in block_strs {
			let (index, block) = Block::parse(block_str)?;
			let x = blocks.get_mut(index as usize)?;
			*x = block;
		}

		// reqs
		let mut requirements = Vec::with_capacity(1024);
		for line in req_str.trim().split('\n') {
			let (area, reqs) = line.split_once(':')?;
			let (w, h) = area.split_once('x')?;
			let w: u8 = w.trim().parse().ok()?;
			let h: u8 = h.trim().parse().ok()?;

			let mut req: Vec<u8> = Vec::with_capacity(blocks.len());
			for item in reqs.split_ascii_whitespace().flat_map(str::parse) {
				req.push(item)
			}
			requirements.push(([w, h], req.into_boxed_slice()));
		}

		let requirements = requirements.into_boxed_slice();

		Some(Self {
			blocks,
			requirements,
		})
	}
}

fn part1(problem: &Problem) -> u32 {
	let mut sum = 0;
	for ([w, h], req) in &problem.requirements {
		let area = *w as u32 * *h as u32;
		let req_area: u32 = problem
			.blocks
			.iter()
			.zip(req)
			.map(|(block, &r)| block.size() as u32 * r as u32)
			.sum();

		// this works
		// wat
		if area >= req_area {
			sum += 1;
		}
	}
	sum
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let problem = Problem::parse(&stdin).unwrap();

	println!("part1: {}", part1(&problem));
}
