app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import Utils exposing [get_input!]
import pf.Stdout

a.DictKey : where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]

count_occurrences : List(a) -> Dict(a, U64) where [a.DictKey]
count_occurrences = |items| {
	items.fold(Dict.empty(), increment_count)
}

increment_count : Dict(a, U64), a -> Dict(a, U64) where [a.DictKey]
increment_count = |counts, item| {
	counts.update(
		item,
		|count| Ok(count.ok_or(0) + 1),
	)
}

n_most_common : Dict(a, U64), U64 -> List(a)
n_most_common = |counts, n| {
	counts
		.to_list()
		.sort_by_reversed(|(_item, count)| count)
		.map(|(item, _count)| item)
		.take_first(n)
}

n_least_common : Dict(a, U64), U64 -> List(a)
n_least_common = |counts, n| {
	counts
		.to_list()
		.sort_by(|(_item, count)| count)
		.map(|(item, _count)| item)
		.take_first(n)
}

parse : Str -> Try(List(U64), [BadNumStr])
parse = |input| {
	input
		.trim_end()
		.split_on("\n")
		.map_try(U64.from_str)
}

solve_part_1 : List(U64) -> Try(U64, [IterWasEmpty])
solve_part_1 = |items| {
	count_occurrences(items)
		|> n_most_common(3)
		.iter()
		.product()
}

solve_part_2 : List(U64) -> Try(U64, [IterWasEmpty])
solve_part_2 = |items| {
	count_occurrences(items)
		|> n_least_common(3)
		.iter()
		.product()
}

example : List(U64)
example = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]

expect solve_part_1(example) == Ok(186276)
expect solve_part_2(example) == Ok(193050)

main! : List(_) => Try({}, _)
main! = |_args| {
	input = get_input!(1)?
	ids = parse(input)?

	part_1_solution = solve_part_1(ids)?
	Stdout.line!(part_1_solution.to_str())?
	expect part_1_solution == 165807936

	part_2_solution = solve_part_2(ids)?
	Stdout.line!(part_2_solution.to_str())?
	expect part_2_solution == 302342992

	Ok({})
}
