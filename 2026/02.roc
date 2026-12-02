## Day 2: Fulminating Farmland
import "./inputs/02.txt" as puzzle_input : Str

main! = |_| {
	echo!("The answer for part1 is: ${part1(repeating_pattern_waypoints, puzzle_input).to_str()}\n")
	echo!("The answer for part2 is: ${part2(repeating_pattern_waypoints, puzzle_input).to_str()}\n")
	Ok({})
}

repeating_pattern_raw = "roygbv"

repeating_pattern_waypoints = parse_input(repeating_pattern_raw)

parse_input : Str -> List(Waypoint)
parse_input = |s| s.trim().to_utf8().map(Waypoint.from_u8)

expect part1(repeating_pattern_waypoints, "obbvb") == 16
expect part1(repeating_pattern_waypoints, "roygbv") == 11
expect part1(repeating_pattern_waypoints, "vbgyor") == 30
expect part1(repeating_pattern_waypoints, "vvvvvv") == 35

Waypoint := [Red, Orange, Yellow, Green, Blue, Violet].{

	is_eq : _
	to_hash : _

	from_u8 : U8 -> Waypoint
	from_u8 = |char| match char {
		'r' => Red
		'o' => Orange
		'y' => Yellow
		'g' => Green
		'b' => Blue
		'v' => Violet
		_ => crash "unexpected waypoint"
	}
}

RepeatingPattern := { waypoints : List(Waypoint), index : U64 }.{

	value : RepeatingPattern -> Waypoint
	value = |{ waypoints, index }| {
		# dbg { waypoints, index }
		if index == waypoints.len() {
			waypoints.first() ?? crash "expected at least one waypoint"
		} else {
			waypoints.get(index % waypoints.len()) ?? crash "out of bounds"
		}
	}

	step : RepeatingPattern -> RepeatingPattern
	step = |current| { ..current, index: (current.index + 1) % current.waypoints.len() }
}

expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 0 }.value() == Red
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 1 }.value() == Green
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 2 }.value() == Blue
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 3 }.value() == Red
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 4 }.value() == Green
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 0 }.step().value() == Green
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 1 }.step().value() == Blue
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 2 }.step().value() == Red
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 3 }.step().value() == Green
expect RepeatingPattern.{ waypoints: [Red, Green, Blue], index: 4 }.step().value() == Blue

part1 : List(Waypoint), Str -> U64
part1 = |waypoints, program_input| {
	var $steps = 0
	var $pattern = RepeatingPattern.{ waypoints, index: 0 }
	var $program = parse_input(program_input)

	while $program.len() > 0 {
		# step forward
		$steps = $steps + 1
		$pattern = $pattern.step()

		# dbg { target: $program.first(), steps: $steps, pattern: $pattern }

		# check if we are at the target waypoint...
		target_waypoint = $program.first() ?? crash "unreachable"
		if $pattern.value() == target_waypoint {
			$program = $program.drop_first(1)
		}
	}

	$steps
}

cost : List(Waypoint) -> (U64, Waypoint -> U64)
cost = |waypoints| {
	# memoise the steps required from any starting index to any next waypoint
	$steps_required : Dict({ index : U64, target : Waypoint }, U64)
	var $steps_required = Dict.empty()

	for waypoint in [Red, Orange, Yellow, Green, Blue, Violet] {
		for index in 0..=waypoints.len() {
			var $steps = 0
			var $pattern = RepeatingPattern.{ waypoints, index }

			while Bool.True {
				# step forward
				$steps = $steps + 1
				$pattern = $pattern.step()

				# dbg { target: $program.first(), steps: $steps, pattern: $pattern }

				# check if we are at the target waypoint...
				if $pattern.value() == waypoint {
					$steps_required = $steps_required.insert({ index, target: waypoint }, $steps)
					break
				}
			}
		}
	}

	|index, target| $steps_required.get({ index, target }) ?? crash "index/target combo wasnt populated"
}

expect cost(repeating_pattern_waypoints)(0, Red) == 6
expect cost(repeating_pattern_waypoints)(0, Yellow) == 2
expect cost(repeating_pattern_waypoints)(0, Blue) == 4
expect cost(repeating_pattern_waypoints)(1, Red) == 5
expect cost(repeating_pattern_waypoints)(1, Yellow) == 1
expect cost(repeating_pattern_waypoints)(1, Blue) == 3

part2 : List(Waypoint), Str -> U64
part2 = |waypoints, program_input| {
	var $total_steps = 0
	var $pattern = RepeatingPattern.{ waypoints, index: 0 }
	var $program = parse_input(program_input)

	prepared_cost = cost(repeating_pattern_waypoints)

	while $program.len() > 0 {
		var $furthest = { next_index: 0, steps_to_take: 0 }
		for waypoint in [Waypoint.Red, Orange, Yellow, Green, Blue, Violet] {
			match $program.find_first_index(|w| w == waypoint) {
				Ok(waypoint_index) => {
					this_cost = prepared_cost($pattern.index, waypoint)
					if this_cost > $furthest.steps_to_take {
						$furthest = { next_index: waypoint_index, steps_to_take: this_cost }
					}
				}
				Err(_) => {}
			}
		}

		# while there is a waypoint in the program, there must be steps to take
		expect $furthest.steps_to_take != 0
		$program = $program.drop_at($furthest.next_index)
		for _ in 1..=$furthest.steps_to_take {
			$pattern = $pattern.step()
			$total_steps = $total_steps + 1
		}

		# dbg { furthest: $furthest, total: $total_steps }
	}

	$total_steps
}

expect part2(repeating_pattern_waypoints, "rybryb") == 32
