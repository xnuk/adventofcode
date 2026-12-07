use std::{collections::HashMap, io};

use microlp::{ComparisonOp, OptimizationDirection, Problem, Variable};

fn main() {
	let stdin = io::stdin();
	let mut line = String::with_capacity(64);
	let mut problem = Problem::new(OptimizationDirection::Minimize);
	let mut variables = HashMap::new();

	fn get_variable(
		variables: &mut HashMap<String, (Variable, Variable)>,
		problem: &mut Problem,
		name: &str,
	) -> (Variable, Variable) {
		*variables.entry(name.to_owned()).or_insert_with(|| {
			let x = problem.add_var(1.0, (i32::MIN as f64, i32::MAX as f64));
			let y = problem.add_var(1.0, (i32::MIN as f64, i32::MAX as f64));
			(x, y)
		})
	}

	fn parse_point(point: &str) -> Option<(i32, i32)> {
		let (x, y) = point.split_once(',')?;
		let x = x.trim().parse().ok()?;
		let y = y.trim().parse().ok()?;
		Some((x, y))
	}

	while stdin.read_line(&mut line).is_ok() {
		if let Some((name, point)) = line.split_once(" is at ") {
			let Some((x, y)) = parse_point(point) else {
				continue;
			};

			let (var_x, var_y) =
				get_variable(&mut variables, &mut problem, name.trim());

			problem.add_constraint([(var_x, 1.0)], ComparisonOp::Eq, x as _);
			problem.add_constraint([(var_y, 1.0)], ComparisonOp::Eq, y as _);
		} else if let Some((name, rest)) = line.split_once(" is between ") {
			let Some((b, c)) = rest.split_once(" and ") else {
				continue;
			};

			let name = get_variable(&mut variables, &mut problem, name.trim());
			let b = get_variable(&mut variables, &mut problem, b.trim());
			let c = get_variable(&mut variables, &mut problem, c.trim());

			problem.add_constraint(
				[(b.0, 0.5), (c.0, 0.5), (name.0, -1.0)],
				ComparisonOp::Eq,
				0.0,
			);
			problem.add_constraint(
				[(b.1, 0.5), (c.1, 0.5), (name.1, -1.0)],
				ComparisonOp::Eq,
				0.0,
			);
		} else if let Some((rest, base)) = line.split_once(" from ") {
			let Some((name, point)) = rest.split_once(" is ") else {
				continue;
			};
			let Some((dx, dy)) = parse_point(point) else {
				continue;
			};

			let name = get_variable(&mut variables, &mut problem, name.trim());
			let base = get_variable(&mut variables, &mut problem, base.trim());

			problem.add_constraint(
				[(name.0, 1.0), (base.0, -1.0)],
				ComparisonOp::Eq,
				dx as _,
			);
			problem.add_constraint(
				[(name.1, 1.0), (base.1, -1.0)],
				ComparisonOp::Eq,
				dy as _,
			);
		} else {
			break;
		}
		line.clear();
	}
	line.clear();

	let outcome = problem.solve().unwrap();
	let solution = outcome.into_solution().unwrap();

	if let Some(&(x, y)) = variables.get("SHOVEL") {
		let x = solution.var_value(x);
		let y = solution.var_value(y);
		println!("part 1: {x},{y}");
	}

	if let Some(&(x, y)) = variables.get("X") {
		let x = solution.var_value(x);
		let y = solution.var_value(y);
		println!("part 2: {x},{y}");
	}
}
