import aoc26/day1
import aoc26/day2
import aoc26/day3
import aoc26/day4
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

pub fn day_2_test() {
  assert day2.part_1("obbvb") == 16
  assert day2.part_1("roygbv") == 11
  assert day2.part_1("vbgyor") == 30
  assert day2.part_1("vvvvvv") == 35

  assert day2.part_2("rybryb") == 32
  assert day2.part_2("vrvbvg") == 33
  assert day2.part_2("groovyyoyo") == 55
  assert day2.part_2("roygbvroygbvroygbv") == 103
}

pub fn day_3_test() {
  assert day3.part_1(
      "
#...#
.....
.....
.....
#...#",
    )
    == 1
  assert day3.part_1(
      "
.#..#
.....
.....
.#..#
.....",
    )
    == 1
  assert day3.part_1(
      "
.....
.....
.##..
.##..
.....",
    )
    == 1
  assert day3.part_1(
      "
#.###
.##.#
##.##
.#.#.
.##.#",
    )
    == 1
  assert day3.part_1(
      "
#...#
.....
..#.#
.....
#.#.#",
    )
    == 2
  assert day3.part_1(
      "
#..#
.##.
.##.
#..#",
    )
    == 2
  assert day3.part_1(
      "
#...#..
.......
..#...#
.......
#...#..
.......
..#...#",
    )
    == 2
  assert day3.part_1(
      "
.##..
.##.#
.....
#.##.
..##.",
    )
    == 2
  assert day3.part_1(
      "#.#.#
.....
#.#.#
.....
#.#.#",
    )
    == 5
  assert day3.part_1(
      "
#####
#####
#####
#####
#####",
    )
    == 30
  //   assert day3.part_2(
  //       "
  // .#...
  // ....#
  // .....
  // #....
  // ...#.",
  //     )
  //     == 1

  //   assert day3.part_2(
  //       "
  // ..#..
  // .....
  // #...#
  // .....
  // ..#..",
  //     )
  //     == 1

  //   assert day3.part_2(
  //       "
  // ...#...
  // .......
  // .......
  // #.....#
  // .......
  // .......
  // ...#...",
  //     )
  //     == 1

  //   assert day3.part_2(
  //       "
  // #..#..#
  // .......
  // .......
  // #..#..#
  // .......
  // .......
  // #..#..#",
  //     )
  //     == 6
}

pub fn day_4_test() {
  assert day4.part_1("ov") == 2

  assert day4.part_1(
      "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???",
    )
    == 16
}
