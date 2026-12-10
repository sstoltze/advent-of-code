import aoc26/day1
import aoc26/day2
import aoc26/day3
import aoc26/day4
import aoc26/day5

// import aoc26/day7
import argv
import gleam/int
import gleam/io

pub fn main() -> Nil {
  let #(file, part_1, part_2) = case argv.load().arguments {
    ["one"] -> {
      #("../input/day1-1.txt", day1.part_1, day1.part_2)
    }
    ["two"] -> {
      #("../input/day2-1.txt", day2.part_1, day2.part_2)
    }
    ["three"] -> {
      #("../input/day3-1.txt", day3.part_1, day3.part_2)
    }
    ["four"] -> {
      #("../input/day4-1.txt", day4.part_1, day4.part_2)
    }
    ["five"] -> {
      #("../input/day5-1.txt", day5.part_1, day5.part_2)
    }
    // ["seven"] -> {
    //   #("../input/day7-1.txt", day7.part_1, day7.part_2)
    // }
    _ -> #("", fn(_x) { 0 }, fn(_x) { 0 })
  }
  let #(_, input) = read_file(file)
  input |> part_1() |> int.to_string() |> io.println()
  input |> part_2() |> int.to_string() |> io.println()
}

@external(erlang, "file", "read_file")
pub fn read_file(file_name: String) -> #(a, String)
