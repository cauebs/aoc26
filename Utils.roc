package [] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.Path

pad_left : Str, U64, U8 -> Str
pad_left = |s, target_length, padding_character| {
	padding_length = target_length - s.count_utf8_bytes()
	padding = List.repeat(padding_character, padding_length)
		|> Str.from_utf8_lossy
	s.with_prefix(padding)
}

input_path : U8 -> Path
input_path = |day| {
	["./inputs/day", day.to_str() |> pad_left(2, '0'), ".txt"]
		|> Str.join_with("")
		|> Path.utf8
}

get_input! : U8 => Try(Str, _)
get_input! = |day| {
	input_path(day).read_utf8!()
}
