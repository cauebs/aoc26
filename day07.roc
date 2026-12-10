app [main!] {
	parser: "https://github.com/lukewilliamboswell/roc-parser/releases/download/7.0.0/AQYo9jyEyvvZDqbburZzjF2v1H2Ei1PSsipXYeQypWyh.tar.zst",
	pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
}

import Utils exposing [get_input!]
import pf.OsStr
import pf.Stdout
import parser.Parser
import parser.Parser.Utf8 exposing [codeunit, string]

Location := Str.{
	is_eq : _
	to_hash : _
}

Coordinates := { x : U64, y : U64 }.{
	is_eq : _
	to_hash : _

	to_str : Coordinates -> Str
	to_str = |coords| "${coords.x.to_str()},${coords.y.to_str()}"

	move : Coordinates, Offset -> Coordinates
	move = |coords, offset|
		Coordinates.{
			x: (coords.x.to_i64_wrap() + offset.dx).to_u64_wrap(),
			y: (coords.y.to_i64_wrap() + offset.dy).to_u64_wrap(),
		}

	between : Coordinates, Coordinates -> Coordinates
	between = |coords_1, coords_2|
		Coordinates.{
			x: (coords_1.x + coords_2.x) / 2,
			y: (coords_1.y + coords_2.y) / 2,
		}

	offset_to : Coordinates, Coordinates -> Offset
	offset_to = |coords_1, coords_2| Offset.{
		dx: coords_2.x.to_i64_wrap() - coords_1.x.to_i64_wrap(),
		dy: coords_2.y.to_i64_wrap() - coords_1.y.to_i64_wrap(),
	}
}

Offset := { dx : I64, dy : I64 }.{
	is_eq : _
	to_hash : _

	negate : Offset -> Offset
	negate = |offset| Offset.{ dx: -offset.dx, dy: -offset.dy }
}

Instruction := [
	At({ location : Location, at : Coordinates }),
	From({ location : Location, offset : Offset, from : Location }),
	Between({ location : Location, between : (Location, Location) }),
].{
	is_eq : _
	to_hash : _

	location : Instruction -> Location
	location = |instruction| match instruction {
		At(at) => at.location
		From(from) => from.location
		Between(between) => between.location
	}
}

space = codeunit(' ')

digits = Utf8.digits({})

location_parser : Parser(_, Location, _)
location_parser = Parser.one_of([
	Parser.chomp_while(|b| b != ' ' and b != '\n').map(Str.from_utf8_lossy),
	Parser.Utf8.rest_str({}),
]).map(|name| Location.(name))

coordinates_parser : Parser(_, Coordinates, _)
coordinates_parser = Parser.const(|x| |y| Coordinates.{ x, y })
	.keep(digits)
	.skip(codeunit(','))
	.keep(digits)

positive_offset_parser = Parser.const(|number| number.to_i64_wrap())
	.skip(codeunit('+')).keep(digits)

negative_offset_parser = Parser.const(|number| -number.to_i64_wrap())
	.skip(codeunit('-')).keep(digits)

offset_parser : Parser(_, Offset, _)
offset_parser = Parser.const(|dx| |dy| Offset.{ dx, dy })
	.keep(Parser.one_of([positive_offset_parser, negative_offset_parser]))
	.skip(codeunit(','))
	.keep(Parser.one_of([positive_offset_parser, negative_offset_parser]))

at_instruction_parser : Parser(_, Instruction, _)
at_instruction_parser = Parser.const(|location| |at| At({ location, at }))
	.keep(location_parser)
	.skip(string(" is at "))
	.keep(coordinates_parser)

from_instruction_parser : Parser(_, Instruction, _)
from_instruction_parser = Parser.const(|location| |offset| |from| From({ location, offset, from }))
	.keep(location_parser)
	.skip(string(" is "))
	.keep(offset_parser)
	.skip(string(" from "))
	.keep(location_parser)

between_instruction_parser : Parser(_, Instruction, _)
between_instruction_parser = Parser.const(|location| |a| |b| Between({ location, between: (a, b) }))
	.keep(location_parser)
	.skip(string(" is between "))
	.keep(location_parser)
	.skip(string(" and "))
	.keep(location_parser)

instruction_parser : Parser(_, Instruction, _)
instruction_parser = Parser.one_of([
	at_instruction_parser,
	from_instruction_parser,
	between_instruction_parser,
])

instructions_parser = instruction_parser.sep_by(codeunit('\n'))

group_by : Iter(a), (a -> b) -> Dict(b, List(a)) where [b.is_eq : b, b -> Bool, b.to_hash : b, Hasher -> Hasher]
group_by = |iter, key| iter.fold(
	Dict.empty(),
	|groups, item| groups.update(
		key(item),
		|group| Ok(group.ok_or([]).append(item)),
	),
)

parse_instructions : Str -> Try(Dict(Location, List(Instruction)), _)
parse_instructions = |input|
	instructions_parser.parse_str(input.trim_end())?
		.iter()
		|> group_by(|instruction| instruction.location())
		|> Ok

follow_instruction : Instruction, Dict(Location, List(Instruction)) -> Try(Coordinates, [LocationUnknown])
follow_instruction = |instruction, all_instructions|
	match instruction {
		At({ at, .. }) => at

		From({ offset, from, .. }) =>
			(all_instructions |> locate(from))?
				.move(offset)

		Between({ between: (a, b), .. }) =>
			Coordinates.between(
				all_instructions |> locate(a)?,
				all_instructions |> locate(b)?,
			)
	}
		|> Ok

try_instructions : List(Instruction), Dict(Location, List(Instruction)) -> Try(Coordinates, [LocationUnknown])
try_instructions = |instructions, all_instructions| {
	instructions.map(|instruction| follow_instruction(instruction, all_instructions))
		.keep_oks(|coords| coords).first().map_err(|_| LocationUnknown)
}

locate : Dict(Location, List(Instruction)), Location -> Try(Coordinates, [LocationUnknown])
locate = |all_instructions, target| match all_instructions.get(target) {
	Ok(instructions) => try_instructions(instructions, all_instructions)
	Err(_) => all_instructions |> reverse_locate(target)
}

reverse_locate : Dict(Location, List(Instruction)), Location -> Try(Coordinates, [LocationUnknown])
reverse_locate = |all_instructions, target| {
	others = all_instructions.values().join().keep_oks(
		|instruction| match instruction {
			Between({ location: nearest, between: (farthest, t) })
			| Between({ location: nearest, between: (t, farthest) })
			if t == target => Ok({ nearest, farthest })
			_ => Err(NotHelpful)
		},
	).first().map_err(|_| LocationUnknown)?

	nearest = all_instructions |> locate(others.nearest)?
	farthest = all_instructions |> locate(others.farthest)?

	Ok(nearest.move(farthest.offset_to(nearest)))
}

solve_part_1 = |instructions| {
	instructions |> locate(Location.("SHOVEL"))
}

solve_part_2 = |instructions| {
	instructions |> locate(Location.("X"))
}

example : Str
example =
	\\A is at 10606,13707
	\\B is +17,-161 from A
	\\C is -91,+60 from D
	\\E is at 10379,13888
	\\G is +0,-0 from H
	\\SHOVEL is between F and C
	\\F is at 9960,13817
	\\D is between E and B

example_instructions = parse_instructions(example)
expect example_instructions.map_ok(solve_part_1) == Ok(Ok(Coordinates.({ x: 10185, y: 13797 })))

main! = |_args| {
	input = get_input!(7)?.trim_end()
	instructions = parse_instructions(input)?

	part_1_solution = solve_part_1(instructions)?
	Stdout.line!(part_1_solution.to_str())?
	expect part_1_solution == Coordinates.({ x: 17845, y: 13930 })

	part_2_solution = solve_part_2(instructions)?
	Stdout.line!(part_2_solution.to_str())?
	# expect part_2_solution ==

	Ok({})
}
