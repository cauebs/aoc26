app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import Utils exposing [get_input!]
import pf.OsStr
import pf.Stdout

ColumnIndex : I64

Row : List(ColumnIndex)

Grid := { rows : List(Row) }

Position := { i : I64, j : I64 }.{
	add : Position, Vector -> Position
	add = |start, delta| {
		i: start.i + delta.di,
		j: start.j + delta.dj,
	}

	subtract : Position, Position -> Vector
	subtract = |end, start| {
		di: end.i - start.i,
		dj: end.j - start.j,
	}
}

Vector := { di : I64, dj : I64 }.{
	transpose : Vector -> Vector
	transpose = |v| { di: v.dj, dj: -v.di }
}

parse_tree_grid_line : Str -> Row
parse_tree_grid_line = |line| {
	line.to_utf8().map_with_index(|char, j| (char, j)).keep_oks(
		|(char, j)| match char {
			'#' => Ok(j.to_i64_wrap())
			_ => Err(NotATree)
		},
	)
}

parse_tree_grid : Str -> Grid
parse_tree_grid = |text| {
	lines = text.trim_end().split_on("\n")
	Grid.{ rows: lines.map(parse_tree_grid_line) }
}

tree_in_pos : Position, Grid -> Bool
tree_in_pos = |pos, grid| {
	match grid.rows.get(pos.i.to_u64_wrap()) {
		Ok(row) => row.contains(pos.j)
		_ => False
	}
}

square_exists : Grid, Position, Position -> Bool
square_exists = |grid, first, second| {
	transposed_delta = Position.subtract(second, first).transpose()

	[first, second, first.add(transposed_delta), second.add(transposed_delta)]
		.all(|pos| tree_in_pos(pos, grid))
}

count_straight_squares_starting_in_row : Grid, Row, I64 -> U64
count_straight_squares_starting_in_row = |grid, row, i| {
	row.map_with_index(
		|j, index| row
			.drop_first(index + 1)
			.count_if(|j2| square_exists(grid, { i, j }, { i, j: j2 })),
	).sum()
}

count_straight_squares : Grid -> U64
count_straight_squares = |grid| {
	grid.rows.map_with_index(
		|row, i| {
			count_straight_squares_starting_in_row(grid, row, i.to_i64_wrap())
		},
	).sum()
}

expect
	\\#...#
	\\.....
	\\.....
	\\.....
	\\#...#
		|> parse_tree_grid
		|> count_straight_squares == 1

expect
	\\.#..#
	\\.....
	\\.....
	\\.#..#
	\\.....
		|> parse_tree_grid
		|> count_straight_squares == 1

expect
	\\.....
	\\.....
	\\.##..
	\\.##..
	\\.....
		|> parse_tree_grid
		|> count_straight_squares == 1

expect
	\\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#
		|> parse_tree_grid
		|> count_straight_squares == 1

expect
	\\#..#
	\\.##.
	\\.##.
	\\#..#
		|> parse_tree_grid
		|> count_straight_squares == 2

expect
	\\#...#
	\\.....
	\\..#.#
	\\.....
	\\#.#.#
		|> parse_tree_grid
		|> count_straight_squares == 2

expect
	\\#...#..
	\\.......
	\\..#...#
	\\.......
	\\#...#..
	\\.......
	\\..#...#
		|> parse_tree_grid
		|> count_straight_squares == 2

expect
	\\.##..
	\\.##.#
	\\.....
	\\#.##.
	\\..##.
		|> parse_tree_grid
		|> count_straight_squares == 2

expect
	\\#.#.#
	\\.....
	\\#.#.#
	\\.....
	\\#.#.#
		|> parse_tree_grid
		|> count_straight_squares == 5

expect
	\\#####
	\\#####
	\\#####
	\\#####
	\\#####
		|> parse_tree_grid
		|> count_straight_squares == 30

solve_part_1 : Grid -> U64
solve_part_1 = count_straight_squares

positions_greater_than : Grid, Position -> List(Position)
positions_greater_than = |grid, start| {
	grid.rows
		.map_with_index(
			|row, i| row.keep_oks(
				|other_j| {
					other_i = i.to_i64_wrap()
					if other_i >= start.i and other_j > start.j {
						Ok({ i: other_i, j: other_j })
					} else {
						Err(PositionNotGreater)
					}
				},
			),
		)
		.join()
}

count_squares_starting_in_row : Grid, Row, I64 -> U64
count_squares_starting_in_row = |grid, row, i| {
	row.map(
		|j| {
			first = { i, j }
			positions_greater_than(grid, first)
				.count_if(|second| square_exists(grid, first, second))
		},
	).sum()
}

count_squares : Grid -> U64
count_squares = |grid| {
	grid.rows.map_with_index(
		|row, i| {
			count_squares_starting_in_row(grid, row, i.to_i64_wrap())
		},
	)
		.sum()
}

expect
	\\#...#
	\\.....
	\\.....
	\\.....
	\\#...#
		|> parse_tree_grid
		|> count_squares == 1

expect
	\\.#...
	\\....#
	\\.....
	\\#....
	\\...#.
		|> parse_tree_grid
		|> count_squares == 1

expect
	\\..#..
	\\.....
	\\#...#
	\\.....
	\\..#..
		|> parse_tree_grid
		|> count_squares == 1

expect
	\\....#..
	\\.......
	\\#......
	\\.......
	\\......#
	\\.......
	\\..#....
		|> parse_tree_grid
		|> count_squares == 1

expect
	\\#..#..#
	\\.......
	\\.......
	\\#..#..#
	\\.......
	\\.......
	\\#..#..#
		|> parse_tree_grid
		|> count_squares == 6

expect
	\\..#....
	\\....#..
	\\.#....#
	\\...#...
	\\#....#.
	\\..#....
	\\....#..
		|> parse_tree_grid
		|> count_squares == 6

expect
	\\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#
		|> parse_tree_grid
		|> count_squares == 5

expect
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
		|> parse_tree_grid
		|> count_squares == 196

solve_part_2 : Grid -> U64
solve_part_2 = count_squares

main! : List(OsStr) => Try({}, _)
main! = |_args| {
	input = get_input!(3)?
	grid = parse_tree_grid(input)

	part_1_solution = solve_part_1(grid)
	Stdout.line!(part_1_solution.to_str())?
	expect part_1_solution == 281

	part_2_solution = solve_part_2(grid)
	Stdout.line!(part_2_solution.to_str())?
	expect part_2_solution == 944

	Ok({})
}
