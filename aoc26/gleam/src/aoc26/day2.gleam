import gleam/int
import gleam/list
import gleam/string

const track = [#("r", 0), #("o", 1), #("y", 2), #("g", 3), #("b", 4), #("v", 5)]

pub fn part_1(input: String) -> Int {
  let path = ["r", ..input |> string.trim() |> string.split(on: "")]
  path
  |> list.zip(list.drop(path, 1))
  |> list.fold(from: 0, with: fn(acc, move) {
    let #(from, to) = move
    acc + distance(from, to)
  })
}

pub fn part_2(input: String) -> Int {
  let path = ["r", ..input |> string.trim() |> string.split(on: "")]
  max_dist(path, "r")
}

pub fn distance(from: String, to: String) -> Int {
  case list.key_find(track, from), list.key_find(track, to) {
    Ok(x), Ok(y) if x == y -> 6
    Ok(x), Ok(y) if x < y -> y - x
    Ok(x), Ok(y) if x > y -> y - x + 6
    _, _ -> 0
  }
}

pub fn max_dist(path, at) {
  let count = list.count(path, where: fn(x) { x == at }) - 1
  case list.filter(path, fn(x) { x != at }) {
    [] -> 6 * count
    remaining -> {
      let next = max_dist_from(at, remaining)
      6 * count + distance(at, next) + max_dist(remaining, next)
    }
  }
}

fn max_dist_from(place, path) {
  let assert Ok(x) =
    list.max(path, fn(a, b) {
      int.compare(distance(place, a), distance(place, b))
    })
  x
}
