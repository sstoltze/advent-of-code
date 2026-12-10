import gleam/dict
import gleam/int
import gleam/list
import gleam/result
import gleam/string

pub type Point =
  #(Int, Int)

pub type Location {
  At(Point)
  From(String, Point)
  Between(String, String)
}

pub fn part_1(input: String) -> #(Int, Int) {
  let locations = input |> parse()
  locations
  |> dict.get("SHOVEL")
  |> result.unwrap(At(#(0, 0)))
  |> follow_point(locations)
}

pub fn part_2(input: String) -> #(Int, Int) {
  #(0, 0)
}

pub fn parse(input: String) -> dict.Dict(String, Location) {
  string.split(input, "\n")
  |> list.fold(dict.new(), fn(acc, line) {
    case line |> string.trim() |> string.split(" ") {
      [x, "is", "at", p] -> {
        let assert [Ok(a), Ok(b)] = string.split(p, ",") |> list.map(int.parse)
        dict.insert(acc, x, At(#(a, b)))
      }
      [x, "is", "between", a, "and", b] -> dict.insert(acc, x, Between(a, b))
      [x, "is", p, "from", y] -> {
        let assert [Ok(a), Ok(b)] = string.split(p, ",") |> list.map(int.parse)
        dict.insert(acc, x, From(y, #(a, b)))
      }
      _ -> acc
    }
  })
}

pub fn follow_point(
  location: Location,
  locations: dict.Dict(String, Location),
) -> Point {
  case location {
    At(p) -> p
    From(x, p) -> {
      let assert Ok(#(a, b)) =
        dict.get(locations, x) |> result.map(follow_point(_, locations))
      let #(c, d) = p
      #(a + c, b + d)
    }
    Between(x, y) -> {
      let assert Ok(#(a, b)) =
        dict.get(locations, x) |> result.map(follow_point(_, locations))
      let assert Ok(#(c, d)) =
        dict.get(locations, y) |> result.map(follow_point(_, locations))
      #({ a + c } / 2, { b + d } / 2)
    }
  }
}
