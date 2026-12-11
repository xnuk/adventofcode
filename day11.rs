use std::{io, ops};

enum When {
	Less(i64),
	Greater(i64),
	Always,
}

impl When {
	fn check(&self, acc: i64) -> bool {
		match self {
			When::Always => true,
			When::Less(other) => acc < *other,
			When::Greater(other) => acc > *other,
		}
	}
}

enum InstType {
	Add(i64),
	Sub(i64),
}

impl InstType {
	fn rev(&self) -> Self {
		match self {
			// ans = acc + x => acc = ans - x
			InstType::Add(x) => InstType::Add(-*x),
			// ans = x - acc => acc = x - ans
			InstType::Sub(x) => InstType::Sub(*x),
		}
	}

	fn saturating_calc(&self, acc: i64) -> i64 {
		match self {
			InstType::Add(x) => acc.saturating_add(*x),
			InstType::Sub(x) => (*x).saturating_sub(acc),
		}
	}
}

struct Inst {
	inst: InstType,
	when: When,
}

impl Inst {
	fn parse(line: &str) -> Option<Self> {
		let words: Box<[&str]> = line.split_ascii_whitespace().collect();
		let (expr, cond) =
			words.strip_prefix(&["acc", "="])?.split_at_checked(3)?;

		let inst = match expr {
			["acc", "+", num] => InstType::Add(num.parse().ok()?),
			[num, "-", "acc"] => InstType::Sub(num.parse().ok()?),
			_ => return None,
		};

		let when = match cond {
			[] => When::Always,
			["if", "acc", "<", num] => When::Less(num.parse().ok()?),
			["if", "acc", ">", num] => When::Greater(num.parse().ok()?),
			_ => return None,
		};

		Some(Inst { inst, when })
	}

	fn run(&self, acc: i64) -> i64 {
		if !self.when.check(acc) {
			return acc;
		}

		self.inst.saturating_calc(acc)
	}
}

fn part1(software: &[Inst]) -> i64 {
	let mut acc = 2026;
	for inst in software {
		acc = inst.run(acc);
	}
	acc
}

fn part2(software: &[Inst]) -> usize {
	let mut ranges = Vec::new();
	ranges.push(2026..=2026);

	fn apply(
		range: &ops::RangeInclusive<i64>,
		inst: &InstType,
	) -> ops::RangeInclusive<i64> {
		let start = inst.saturating_calc(*range.start());
		let end = inst.saturating_calc(*range.end());
		if start <= end {
			start..=end
		} else {
			end..=start
		}
	}

	for inst in software.iter().rev() {
		let inst_rev = inst.inst.rev();
		match inst.when {
			When::Always => {
				for range in &mut ranges {
					*range = apply(range, &inst_rev);
				}
			}
			When::Less(other) => {
				let mut new_ranges = Vec::with_capacity(ranges.len() * 2);
				for range in ranges {
					// 1. bypass
					let large = other.max(*range.start())..=(*range.end());

					// 2. inverse
					let inv = apply(&range, &inst_rev);
					let small = (*inv.start())..=((other - 1).min(*inv.end()));

					new_ranges.push(large);
					new_ranges.push(small);
				}
				ranges = new_ranges;
			}
			When::Greater(other) => {
				let mut new_ranges = Vec::with_capacity(ranges.len() * 2);
				for range in ranges {
					// 1. bypass
					let small = (*range.start())..=(other.min(*range.end()));

					// 2. inverse
					let inv = apply(&range, &inst_rev);
					let large = ((other + 1).max(*inv.start()))..=(*inv.end());

					new_ranges.push(large);
					new_ranges.push(small);
				}
				ranges = new_ranges;
			}
		}

		ranges.sort_unstable_by_key(|range| [*range.start(), *range.end()]);
		let mut next: Vec<ops::RangeInclusive<i64>> =
			Vec::with_capacity(ranges.len());

		for range in ranges {
			if range.is_empty() {
				continue;
			}
			if let Some(before) = next.last_mut()
				&& *before.end() + 1 >= *range.start()
			{
				*before = (*before.start())..=(*range.end());
			} else {
				next.push(range);
			}
		}
		ranges = next;
	}

	let mut sum = 0usize;
	for range in ranges {
		sum += (*range.end() - *range.start() + 1) as usize;
	}
	sum
}

fn main() {
	let mut line = String::with_capacity(128);
	let stdin = io::stdin();

	let mut software = Vec::new();
	while stdin.read_line(&mut line).unwrap_or(0) > 0 {
		let Some(inst) = Inst::parse(&line) else {
			break;
		};
		software.push(inst);
		line.clear();
	}

	println!("part 1: {}", part1(&software));
	println!("part 2: {}", part2(&software));
}
