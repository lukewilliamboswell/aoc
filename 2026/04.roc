## Day 4: Perilous Pier
import "./inputs/04.txt" as puzzle_input : Str

main! = |_| {
	echo!("The answer for part1 is: ${part1(puzzle_input).to_str()}\n")
	Ok({})
}

part1 = |input|
	parse(input)
		.keep_oks(
			|barcode| {
				match shortest_pattern({ barcode, prefix: [] }) {
					Ok(candidates) => candidates.sort_by(List.len).first()
					Err(NoMatch) => crash "expecting to find at least one match"
				}
			},
		)
		.map(List.len)
		.sum()

Color := [R, O, Y, G, B, V, UNK].{

	is_eq = |first, second| match (first, second) {
		(UNK, _) | (_, UNK) | (R, R) | (O, O) | (Y, Y) | (G, G) | (B, B) | (V, V) => True
		_ => False
	}

	from_u8 : U8 -> Color
	from_u8 = |char| match char {
		'r' => R
		'o' => O
		'y' => Y
		'g' => G
		'b' => B
		'v' => V
		'?' => UNK
		_ => crash "unexpected input character"
	}
}

parse : Str -> List(List(Color))
parse = |input| input.trim().split_on("\n").map(|line| line.to_utf8().map(Color.from_u8))

shortest_pattern : { barcode : List(Color), prefix : List(Color) } -> Try(List(List(Color)), [NoMatch])
shortest_pattern = |{ barcode, prefix }| {
	if prefix.len() > 0 and expand_pattern({ barcode, prefix }) == barcode {
		Ok([prefix])
	} else {
		next_idx = prefix.len()
		match barcode.get(next_idx) {
			Err(OutOfBounds) => Err(NoMatch)
			Ok(UNK) => {
				[R, O, Y, G, B, V]
					.fold(
						[],
						|candidates, color| {
							match shortest_pattern({
								barcode: barcode.set(next_idx, color) ?? crash "inserting color OOB",
								prefix: prefix.append(color),
							}) {
								Ok(candidate) => candidates.append(candidate)
								Err(_) => candidates
							}
						},
					)
					.join()
					.sort_by(List.len)
					|> Ok
			}
			Ok(color) => shortest_pattern({ barcode, prefix: prefix.append(color) })
		}
	}
}

test_help = |barcode, expected| {
	candidates = shortest_pattern({ barcode, prefix: [] }) ?? crash "should find something"
	sorted = candidates.sort_by(List.len)
	first = sorted.first()

	# dbg ("candidates, sorted, first", candidates, sorted, first)

	first == Ok(expected)
}

expect test_help([R, G, B, R, G, B, R, G, B, R], [R, G, B])
expect test_help([UNK, R, V], [V, R])
expect test_help([O, UNK, UNK, V, UNK, UNK, UNK, Y], [O, R, Y, V, R])
expect test_help([UNK, UNK, B, G, UNK, V, UNK, UNK], [R, V, B, G])
expect test_help([UNK, UNK, B, UNK, UNK, UNK, UNK, UNK], [B])

expand_pattern : { barcode : List(Color), prefix : List(Color) } -> List(Color)
expand_pattern = |{ barcode, prefix }| {
	extended = prefix.repeat(1 + (barcode.len() // prefix.len())).join()
	extended.drop_last(extended.len() - barcode.len())
}

expect expand_pattern({ barcode: [R, O, Y, B], prefix: [R, B, G] }) == [R, B, G, R]
expect expand_pattern({ barcode: [R, G, B, R, G, B, R, G, B, R], prefix: [R, G, B] }) == [R, G, B, R, G, B, R, G, B, R]
