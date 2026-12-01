import aoc26/day1
import gleam/list
import gleeunit

pub fn main() -> Nil {
  gleeunit.main()
}

pub fn day_one_test() {
  let input =
    "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"

  assert day1.parse(input) |> list.take(3) == [57, 43, 76]

  assert day1.part_1(input) == 186_276
  assert day1.part_2(input) == 193_050
}
