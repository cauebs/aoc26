app [main!] {
	parser: "https://github.com/lukewilliamboswell/roc-parser/releases/download/7.0.0/AQYo9jyEyvvZDqbburZzjF2v1H2Ei1PSsipXYeQypWyh.tar.zst",
	pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
}

import Utils exposing [get_input!]
import pf.OsStr
import pf.Stdout
import parser.Parser
import parser.Parser.Utf8 exposing [codeunit, string]

Button := [Append(U8), Multiply(U8), Divide(U8), Replace(U8, U8), Octal, Backspace].{
	is_eq : _
	to_hash : _
}

in_brackets = |parser| parser.between(Parser.Utf8.codeunit('['), Parser.Utf8.codeunit(']'))

digit_parser = Utf8.digit({}).map(|d| d.to_u8_try() ?? crash "digit_parser")

append_button_parser : Parser(_, Button, _)
append_button_parser = in_brackets(digit_parser).map(|d| Append(d))

multiply_button_parser : Parser(_, Button, _)
multiply_button_parser = in_brackets(
	Parser.const(|d| Multiply(d))
		.skip(codeunit('*'))
		.keep(digit_parser),
)

divide_button_parser : Parser(_, Button, _)
divide_button_parser = in_brackets(
	Parser.const(|d| Divide(d))
		.skip(codeunit('/'))
		.keep(digit_parser),
)

replace_button_parser : Parser(_, Button, _)
replace_button_parser = in_brackets(
	Parser.const(|d1| |d2| Replace(d1, d2))
		.keep(digit_parser)
		.skip(string("->"))
		.keep(digit_parser),
)

octal_button_parser : Parser(_, Button, _)
octal_button_parser = in_brackets(string("oct").map(|_| Octal))

backspace_button_parser : Parser(_, Button, _)
backspace_button_parser = in_brackets(string("bksp").map(|_| Backspace))

button_parser = Parser.one_of([
	append_button_parser,
	multiply_button_parser,
	divide_button_parser,
	replace_button_parser,
	octal_button_parser,
	backspace_button_parser,
])

buttons_parser = button_parser.sep_by(Parser.Utf8.codeunit(' '))

parse_buttons : Str -> Try(List(Button), _)
parse_buttons = |input| {
	input.trim_end()
		|> buttons_parser.parse_str()
}

from_digits = |digits| U64.from_int_digits(digits)
	?? crash "from_digits(${Str.inspect(digits)})"

to_digits : U64 -> List(U8)
to_digits = |number|
	number.to_str().to_utf8().map_try(
		|character| {
			[character]
				|> Str.from_utf8_lossy
				|> U8.from_str
		},
	) ?? crash "to_digits"

to_octal_aux = |number| {
	match number {
		0 => []
		_ => {
			new_digit = (number % 8).to_u8_try() ?? crash "to_octal_aux(${number.to_str()})"
			to_octal_aux(number / 8).append(new_digit)
		}
	}
}

to_octal = |number| match to_octal_aux(number) {
	[] => 0
	digits => from_digits(digits)
}

press_button : List(U8), Button -> List(U8)
press_button = |on_screen, button| {
	new_digits = match button {
		Append(d) => on_screen.append(d)
		Multiply(n) => (from_digits(on_screen) * n.to_u64()) |> to_digits
		Divide(n) => (from_digits(on_screen) / n.to_u64()) |> to_digits
		Replace(d1, d2) => on_screen.map(
			|digit| if (digit == d1) d2 else digit,
		)
		Octal => from_digits(on_screen) |> to_octal |> to_digits
		Backspace => match on_screen.drop_last(1) {
			[] => [0]
			l => l
		}
	}

	if (new_digits.len() > 4) on_screen else new_digits
}

after_one_button_press : List(U8), List(Button) -> Set(List(U8))
after_one_button_press = |on_screen, buttons| {
	buttons.map(|button| press_button(on_screen, button))
		|> Set.from_list
}

after_n_button_presses : List(U8), U64, List(Button) -> Set(List(U8))
after_n_button_presses = |initial, n, buttons| {
	match n {
		0 => Set.single(initial)
		_ => after_n_button_presses(initial, n - 1, buttons)
			.join_map(|on_screen| after_one_button_press(on_screen, buttons))
	}
}

solve_part_1 = |buttons| {
	[0] |> after_n_button_presses(3, buttons)
		.map(from_digits).to_list().sum()
}

fix : a, (a -> a) -> a where [a.is_eq : a, a -> Bool]
fix = |initial, func| {
	new = func(initial)
	if (new == initial) initial else fix(new, func)
}

solve_part_2 = |buttons| {
	fix(
		Set.single([0]),
		|states| {
			states.map(|on_screen| after_one_button_press(on_screen, buttons))
				.fold(Set.empty(), Set.union)
		},
	).map(from_digits).to_list().sum()
}

example : Str
example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

example_buttons = parse_buttons(example)
expect example_buttons.map_ok(solve_part_1) == Ok(4268)
expect example_buttons.map_ok(solve_part_2) == Ok(35332647)

main! = |_args| {
	input = get_input!(5)?.trim_end()
	buttons = parse_buttons(input)?

	part_1_solution = solve_part_1(buttons)
	Stdout.line!(part_1_solution.to_str())?
	expect part_1_solution == 18997

	part_2_solution = solve_part_2(buttons)
	Stdout.line!(part_2_solution.to_str())?
	expect part_2_solution == 41593922

	Ok({})
}
