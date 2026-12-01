## Day 1: Dusty Shed
import "./inputs/01.txt" as puzzle_input : Str

main! = |_| {
    echo!("The answer for part1 is: ${part1(puzzle_input).to_str()}\n")
    echo!("The answer for part2 is: ${part2(puzzle_input).to_str()}\n")
	Ok({})
}

example = {
    input: "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76\n",
    part1: 186276.U64,
    part2: 193050.U64,
}

expect part1(example.input) == example.part1
expect part2(example.input) == example.part2

parse_input : Str -> List(U64)
parse_input = |s| s.trim().split_on("\n").map_try(U64.from_str) ?? crash "invalid input"

count_numbers : List(U64) -> Dict(U64, U64)
count_numbers = |numbers_to_count| {
	count_numbers_help : { numbers : List(U64), counts : Dict(U64, U64) } -> _
	count_numbers_help = |{ numbers, counts }| {
		match numbers {
			[] => crash "should have return on the last id"
			[last_id] => {
				prev_count = counts.get(last_id) ?? 0
				{
					numbers: [],
					counts: counts.insert(last_id, prev_count + 1),
				}
			}
			[first_id, .. as remaining_ids] => {
				prev_count = counts.get(first_id) ?? 0
				count_numbers_help({
					numbers: remaining_ids,
					counts: counts.insert(first_id, prev_count + 1),
				})
			}
		}
	}

	count_numbers_help({
		numbers: numbers_to_count,
		counts: Dict.with_capacity(numbers_to_count.len()),
	}).counts
}

part1 : Str -> U64
part1 = |input| {
	numbers = parse_input(input)
	counted = count_numbers(numbers)
	sorted = counted.to_list().sort_by(|(_, value)| value).rev()
	match sorted {
		[first, second, third, ..] => first.0 * second.0 * third.0
		_ => crash "expected more numbers"
	}
}

part2 : Str -> U64
part2 = |input| {
	numbers = parse_input(input)
	counted = count_numbers(numbers)
	sorted = counted.to_list().sort_by(|(_, value)| value)
	match sorted {
		[first, second, third, ..] => first.0 * second.0 * third.0
		_ => crash "expected more numbers"
	}
}
