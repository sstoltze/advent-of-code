import aoc26/day1
import aoc26/day2
import aoc26/day3
import aoc26/day4
import aoc26/day5
import aoc26/day7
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
  // assert day3.part_2(
  //     // 0,1 - 1,4
  //     // 3,0 - 4,3
  //     // 0,1 - 0,5
  //     // 4,1 - 4,5
  //     "
  // .#...
  // ....#
  // .....
  // #....
  // ...#.",
  //   )
  //   == 1

  // assert day3.part_2(
  //     "
  // ..#..
  // .....
  // #...#
  // .....
  // ..#..",
  //   )
  //   == 1

  // assert day3.part_2(
  //     "
  // ...#...
  // .......
  // .......
  // #.....#
  // .......
  // .......
  // ...#...",
  //   )
  //   == 1

  // assert day3.part_2(
  //     "
  // #..#..#
  // .......
  // .......
  // #..#..#
  // .......
  // .......
  // #..#..#",
  //   )
  //   == 6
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

pub fn day_5_test() {
  assert day5.press_button(0, day5.Multiply(11)) == 0
  assert day5.press_button(123, day5.Multiply(11)) == 1353
  assert day5.press_button(118, day5.Divide(7)) == 16
  assert day5.press_button(16, day5.Divide(7)) == 2
  assert day5.press_button(101, day5.Replace(1, 8)) == 808
  assert day5.press_button(123, day5.Octal) == 173
  assert day5.press_button(173, day5.Octal) == 255
  assert day5.press_button(26, day5.Backspace) == 2
  assert day5.press_button(2, day5.Backspace) == 0
  assert day5.press_button(0, day5.Backspace) == 0
  assert day5.part_1("[9] [*9] [/2] [1->9] [oct] [bksp]") == 4268
  assert day5.press_button(8192, day5.Multiply(2)) == 8192
  assert day5.part_2("[9] [*9] [/2] [1->9] [oct] [bksp]") == 35_332_647
}

pub fn day_7_test() {
  assert day7.part_1(
      "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B",
    )
    == #(10_185, 13_797)
}
