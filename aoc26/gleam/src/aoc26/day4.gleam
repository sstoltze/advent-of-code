import gleam/int
import gleam/list
import gleam/string

pub fn part_1(input: String) -> Int {
  input
  |> string.trim()
  |> string.split(on: "\n")
  |> list.fold(0, fn(acc, barcode) { acc + calculate_instructions(barcode) })
}

pub fn part_2(input: String) -> Int {
  input
  |> string.trim()
  |> string.replace(each: "\n", with: "")
  |> calculate_instructions()
}

fn calculate_instructions(barcode: String) -> Int {
  let graphemes = string.to_graphemes(barcode)
  list.fold_until(
    int.range(1, string.length(barcode) + 1, [], list.prepend) |> list.reverse(),
    0,
    fn(_, i) {
      case
        list.take(graphemes, i)
        |> matches(graphemes)
      {
        True -> list.Stop(i)
        False -> list.Continue(i)
      }
    },
  )
}

fn matches(candidate, barcode) -> Bool {
  let #(continue, updated_candidate) =
    list.fold_until(list.zip(candidate, barcode), #(True, []), fn(acc, pair) {
      let #(_, w) = acc
      case pair {
        #("?", b) -> list.Continue(#(True, [b, ..w]))
        #(c, "?") -> list.Continue(#(True, [c, ..w]))
        #(x, y) if x == y -> list.Continue(#(True, [x, ..w]))
        _ -> list.Stop(#(False, []))
      }
    })
  case continue, list.drop(barcode, list.length(candidate)) {
    False, _ -> False
    True, [] -> True
    True, remaining -> matches(list.reverse(updated_candidate), remaining)
  }
}
