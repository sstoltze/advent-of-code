import gleam/dict
import gleam/function
import gleam/int
import gleam/list
import gleam/pair
import gleam/string

pub fn part_1(input) {
  input |> parse() |> list.take(3) |> list.fold(1, int.multiply)
}

pub fn part_2(input) {
  input
  |> parse()
  |> list.reverse()
  |> list.take(3)
  |> list.fold(1, int.multiply)
}

pub fn parse(input: String) -> List(Int) {
  string.split(input, on: "\n")
  |> list.filter_map(int.parse)
  |> list.group(by: function.identity)
  |> dict.to_list()
  |> list.sort(by: fn(a, b) {
    int.compare(list.length(pair.second(b)), list.length(pair.second(a)))
  })
  |> list.map(pair.first)
}
