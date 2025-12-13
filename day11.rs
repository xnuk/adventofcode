use std::{
	collections::{HashMap, VecDeque},
	hash::Hash,
	io,
};

type Three = [u8; 3];

fn parse(input: &str) -> HashMap<Three, Box<[Three]>> {
	fn three(word: &str) -> Option<Three> {
		let z = word.as_bytes();
		if z.len() != 3 {
			return None;
		}
		Some([z[0], z[1], z[2]])
	}
	fn line_parser(line: &str) -> Option<(Three, Box<[Three]>)> {
		let (key, rest) = line.split_once(':')?;
		let key = three(key)?;
		let values = rest.split_ascii_whitespace().map_while(three).collect();
		Some((key, values))
	}

	HashMap::from_iter(input.trim().split('\n').map_while(line_parser))
}

fn count_path<K: Eq + Hash + Clone>(
	map: &HashMap<K, Box<[K]>>,
	cache: &mut HashMap<(K, K), u64>,
	start: &K,
	end: &K,
) -> u64 {
	if start == end {
		return 1;
	}

	let Some(nodes) = map.get(start) else {
		return 0;
	};

	let key = (start.clone(), end.clone());

	if let Some(val) = cache.get(&key) {
		return *val;
	}

	let mut sum = 0;
	for node in nodes {
		sum += count_path(map, cache, node, end);
	}

	cache.insert(key, sum);

	sum
}

fn part1(map: &HashMap<Three, Box<[Three]>>) -> u64 {
	count_path(map, &mut HashMap::new(), b"you", b"out")
}

fn part2(map: &HashMap<Three, Box<[Three]>>) -> u64 {
	let mut cache = HashMap::new();

	let mut fft_dac = count_path(map, &mut cache, b"fft", b"dac");
	let [mid_1, mid_2] = if fft_dac > 0 {
		[b"fft", b"dac"]
	} else {
		fft_dac = count_path(map, &mut cache, b"dac", b"fft");
		[b"dac", b"fft"]
	};

	count_path(map, &mut cache, b"svr", mid_1)
		* fft_dac
		* count_path(map, &mut cache, mid_2, b"out")
}

fn main() {
	let stdin = io::read_to_string(io::stdin()).unwrap();
	let map = parse(&stdin);

	println!("part1: {}", part1(&map));
	println!("part2: {}", part2(&map));
}
