app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import Utils exposing [get_input!]
import pf.OsStr
import pf.Stdout

Color := [Red, Orange, Yellow, Blue, Green, Violet, Any].{
	is_eq : _
	to_hash : _
}

parse_barcode : Str -> List(Color)
parse_barcode = |line| {
	line.to_utf8().map(
		|character| match character {
			'r' => Red
			'o' => Orange
			'y' => Yellow
			'b' => Blue
			'g' => Green
			'v' => Violet
			'?' => Any
			_ => crash "unexpected character"
		},
	)
}

barcode_segments_match : List(Color), U64 -> Bool
barcode_segments_match = |barcode, instruction_length| {
	for index_in_instruction in (0..<instruction_length) {
		overlaying_indices_in_barcode = {
			(index_in_instruction..<barcode.len()).step_by(instruction_length)
		}

		var $expected_color = Any
		for index_in_barcode in overlaying_indices_in_barcode {
			current_color = barcode.get(index_in_barcode) ?? crash "unexpected"
			match ($expected_color, current_color) {
				(Any, _) => {
					$expected_color = current_color
				}
				(_, Any) => {}
				(_, _) if current_color == $expected_color => {}
				(_, _) => return False
			}
		}
	}

	True
}

min_instructions : List(Color) -> U64
min_instructions = |colors| {
	for length in (1..<colors.len()) {
		if barcode_segments_match(colors, length) {
			return length
		}
	}
	colors.len()
}

expect parse_barcode("rgbrgbrgbr") |> min_instructions == 3
expect parse_barcode("?rv") |> min_instructions == 2
expect parse_barcode("o??v???y") |> min_instructions == 5
expect parse_barcode("??bg?v??") |> min_instructions == 4
expect parse_barcode("??b?????") |> min_instructions == 1
expect parse_barcode("???") |> min_instructions == 1

main! : List(OsStr) => Try({}, _)
main! = |_args| {
	input = get_input!(4)?

	part_1_barcodes = input.trim_end().split_on("\n").map(parse_barcode)
	part_1_solution = part_1_barcodes.map(min_instructions).sum()
	Stdout.line!(part_1_solution.to_str())?
	expect part_1_solution == 7987

	part_2_barcode = input.replace_each("\n", "") |> parse_barcode
	part_2_solution = min_instructions(part_2_barcode)
	Stdout.line!(part_2_solution.to_str())?
	expect part_2_solution == 1867

	Ok({})
}
