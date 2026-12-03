## Day 3: Foggy Forest
import "./inputs/03.txt" as puzzle_input : Str

main! = |_| {
	echo!("The answer for part1 is: ${part1(puzzle_input).to_str()}\n")
	# echo!("The answer for part2 is: ${part2(repeating_pattern_waypoints, puzzle_input).to_str()}\n")
	Ok({})
}

Tree : { i : U64, j : U64 }

# i increases downwards
# j incresase rightwards
parse_map : Str -> { trees : List(Tree), width : U64, height : U64 }
parse_map = |input| {
	lines = input.trim().split_on("\n")

	width = lines.first().map_ok(|line| line.to_utf8().len()) ?? crash "expected at least one line"
	height = lines.len()

	var $trees = List.with_capacity(width * height)
	var $i = 0
	var $j = 0
	for line in input.trim().split_on("\n") {
		for char in line.to_utf8() {
			if char == '#' {
				$trees = $trees.append({ i: $i, j: $j })
			}
			$j = $j + 1
		}
		$i = $i + 1
		$j = 0
	}

	{ width, height, trees: $trees }
}

sort_trees = |first, second| if (first.i <= second.i or first.j <= second.j) Before else After

get_tree_at : List(Tree), U64 -> Tree
get_tree_at = |trees, idx| trees.get(idx) ?? crash "unreachable, tree index OOB"

get_tree_at_i = |trees, idx| trees.get(idx).map_ok(|{ i, .. }| i) ?? crash "unreachable, index next tree index"

get_tree_at_j = |trees, idx| trees.get(idx).map_ok(|{ j, .. }| j) ?? crash "unreachable, index next tree index"

quad_spaced_trees : List(Tree) -> List({ top_left : Tree, top_right : Tree, bottom_left : Tree, bottom_right : Tree })
quad_spaced_trees = |trees| {
	var $quad_trees = []

	for top_left_index in 0..=(trees.len() - 1) {
		top_left = get_tree_at(trees, top_left_index)

		# dbg ("top_left", top_left)

		# look for other trees in the same row
		# scan forwards from current top_left_index
		# but only until we get to the end of the line
		var $next_index = top_left_index + 1
		while $next_index < trees.len() {
			top_right = get_tree_at(trees, $next_index)

			# dbg ("top_right", top_right)

			is_same_line = top_left.i == top_right.i
			if is_same_line {
				candidate_box_size = top_right.j - top_left.j

				# at this point we have two points, the top_left, and top_right... we can scan forwards
				# to find the other two if they exist... we can skip anything not in the right line or col(s)
				bottom_left = { ..top_left, i: top_left.i + candidate_box_size }
				bottom_right = { ..top_right, i: top_right.i + candidate_box_size }

				# dbg ("candidate_box_size", candidate_box_size)
				# dbg ("bottom_left", bottom_left)
				# dbg ("bottom_right", bottom_right)

				var $bottom_left = NotFound
				var $bottom_right = NotFound
				var $next_next_index = $next_index # not a very creative name :rip:
				while $next_next_index < trees.len() {
					this_tree = get_tree_at(trees, $next_next_index)

					# stop scanning if we've gone past the bottom box
					if (this_tree.i > (top_left.i + candidate_box_size)) break

					if this_tree == bottom_left {
						$bottom_left = Found
					}

					if this_tree == bottom_right {
						$bottom_right = Found
					}

					# stop scanning if we've found a box
					if $bottom_left == Found and $bottom_right == Found {
						$quad_trees = $quad_trees.append({ top_left, top_right, bottom_left, bottom_right })
						break
					}

					# dbg ("$next_next_index", $next_next_index, bottom_left, bottom_right)

					$next_next_index = $next_next_index + 1
				}
			} else {
				break
			}
			$next_index = $next_index + 1
		}
	}

	$quad_trees
}

first_example =
	\\#...#
	\\.....
	\\.....
	\\.....
	\\#...#

second_example =
	\\.#..#
	\\.....
	\\.....
	\\.#..#
	\\.....

third_example =
	\\.....
	\\.....
	\\.##..
	\\.##..
	\\.....

fourth_example =
	\\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#

fifth_example =
	\\#..#
	\\.##.
	\\.##.
	\\#..#

sixth_example =
	\\#...#
	\\.....
	\\..#.#
	\\.....
	\\#.#.#

seventh_example =
	\\#...#..
	\\.......
	\\..#...#
	\\.......
	\\#...#..
	\\.......
	\\..#...#

eigth_example =
	\\.##..
	\\.##.#
	\\.....
	\\#.##.
	\\..##.

ninth_example =
	\\#.#.#
	\\.....
	\\#.#.#
	\\.....
	\\#.#.#

tenth_example =
	\\#####
	\\#####
	\\#####
	\\#####
	\\#####

part1 = |input| quad_spaced_trees(parse_map(input).trees.sort_with(sort_trees)).len()

expect part1(first_example) == 1
expect part1(second_example) == 1
expect part1(third_example) == 1
expect part1(fourth_example) == 1
expect part1(fifth_example) == 2
expect part1(sixth_example) == 2
expect part1(seventh_example) == 2
expect part1(eigth_example) == 2
expect part1(ninth_example) == 5
expect part1(tenth_example) == 30
