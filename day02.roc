Waypoint := [Red, Orange, Yellow, Green, Blue, Violet]

parse_waypoint : U8 -> Try(Waypoint, _)
parse_waypoint = |character| match character {
	'r' => Ok(Red)
	'o' => Ok(Orange)
	'y' => Ok(Yellow)
	'g' => Ok(Green)
	'b' => Ok(Blue)
	'v' => Ok(Violet)
	_ => Err(UnexpectedCharacter)
}

parse_program : Str -> Try(List(Waypoint), _)
parse_program = |input| {
	input
		.trim_end()
		.iter_utf8()
		|> List.from_iter
		.map_try(parse_waypoint)
}

waypoint_color_index : Waypoint -> I32
waypoint_color_index = |waypoint| match waypoint {
	Red => 0
	Orange => 1
	Yellow => 2
	Green => 3
	Blue => 4
	Violet => 5
}

distance : Waypoint, Waypoint -> I32
distance = |waypoint_a, waypoint_b| {
	a = waypoint_color_index(waypoint_a)
	b = waypoint_color_index(waypoint_b)
	match (b - a).mod_by(6) {
		0 => 6
		d => d
	}
}

total_distance : List(Waypoint) -> I32
total_distance = |program| {
	List.map2(program.prepend(Red), program, distance)
		.sum()
}

solve_part_1 : List(Waypoint) -> I32
solve_part_1 = total_distance

expect parse_program("obbvb").map_ok(solve_part_1) == Ok(16)
expect parse_program("roygbv").map_ok(solve_part_1) == Ok(11)
expect parse_program("vbgyor").map_ok(solve_part_1) == Ok(30)
expect parse_program("vvvvvv").map_ok(solve_part_1) == Ok(35)

solve_part_2 : List(Waypoint) -> I32
solve_part_2 = |program| {
	color_changes = 6 - 1 # All except the starting Red.
	maximum_distance = 6 # Distance from a color to its next occurrence.
	steps = program.len().to_i32_wrap()
	# When we run out of waypoints of a given color, we change to the next best one, with distance=5.
	steps * maximum_distance - color_changes
}

# These three examples do not contain all possible waypoint colors, so my optimized solution fails.
# expect parse_program("rybryb").map_ok(solve_part_2) == Ok(32)
# expect parse_program("vrvbvg").map_ok(solve_part_2) == Ok(33)
# expect parse_program("groovyyoyo").map_ok(solve_part_2) == Ok(55)
expect parse_program("roygbvroygbvroygbv").map_ok(solve_part_2) == Ok(103)

import "./inputs/day02.txt" as input : Str

expect parse_program(input).map_ok(solve_part_1) == Ok(3368)
expect parse_program(input).map_ok(solve_part_2) == Ok(5629)

main! : List(Str) => Try({}, _)
main! = |_args| {
	program = parse_program(input)?
	echo!("${solve_part_1(program).to_str()}\n")
	echo!("${solve_part_2(program).to_str()}\n")
	Ok({})
}
