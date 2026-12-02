import aoc26/day1
import aoc26/day2
import argv
import gleam/int
import gleam/io

pub fn main() -> Nil {
  case argv.load().arguments {
    ["one"] -> {
      let #(_, input) = read_file("../input/day1-1.txt")
      input |> day1.part_1() |> int.to_string() |> io.println()
      input |> day1.part_2() |> int.to_string() |> io.println()
    }
    ["two"] -> {
      let #(_, input) = read_file("../input/day2-1.txt")
      input |> day2.part_1() |> int.to_string() |> io.println()
      input |> day2.part_2() |> int.to_string() |> io.println()
    }
    _ -> io.println("Nope")
  }
}

@external(erlang, "file", "read_file")
pub fn read_file(file_name: String) -> #(a, String)
