import gleam/int
import gleam/list
import gleam/result
import gleam/string

pub type Button {
  Nothing
  Append(Int)
  Multiply(Int)
  Divide(Int)
  Replace(Int, Int)
  Octal
  Backspace
}

pub type Display =
  Int

pub fn part_1(input: String) -> Int {
  input
  |> parse()
  |> run(3)
  |> int.sum()
}

pub fn part_2(input: String) -> Int {
  input |> parse() |> run_until_done([0]) |> int.sum()
}

pub fn parse(input: String) -> List(Button) {
  let buttons =
    string.split(input, " ")
    |> list.filter(fn(s) { !string.is_empty(s) })
    |> list.map(parse_button)
  [Nothing, ..buttons]
}

pub fn run(buttons: List(Button), presses: Int) -> List(Display) {
  list.fold(
    int.range(0, presses, [], list.prepend) |> list.reverse(),
    [0],
    fn(current_displays, _) {
      list.flat_map(current_displays, fn(d) {
        list.map(buttons, press_button(d, _))
      })
      |> list.unique()
    },
  )
}

pub fn run_until_done(
  buttons: List(Button),
  displays: List(Display),
) -> List(Display) {
  let updated_displays =
    list.flat_map(displays, fn(d) { list.map(buttons, press_button(d, _)) })
    |> list.unique()
    |> list.sort(int.compare)
  case updated_displays == displays {
    True -> displays
    False -> run_until_done(buttons, updated_displays)
  }
}

pub fn press_button(display: Display, button: Button) -> Display {
  let new_value = case button {
    Nothing -> display
    Append(n) ->
      display
      |> int.to_string()
      |> string.append(int.to_string(n))
      |> int.parse()
      |> result.unwrap(0)
    Multiply(n) -> n * display
    Divide(n) -> display / n
    Replace(from, to) ->
      display
      |> int.to_string()
      |> string.replace(int.to_string(from), int.to_string(to))
      |> int.parse()
      |> result.unwrap(0)
    Octal -> display |> int.to_base8() |> int.parse() |> result.unwrap(0)
    Backspace ->
      display
      |> int.to_string()
      |> string.drop_end(1)
      |> int.parse()
      |> result.unwrap(0)
  }
  case string.length(int.to_string(new_value)) {
    n if n >= 5 -> display
    _ -> new_value
  }
}

fn parse_button(input: String) -> Button {
  case string.trim(input) {
    "[*" <> n -> {
      n
      |> string.replace("]", "")
      |> int.parse()
      |> result.unwrap(0)
      |> Multiply
    }
    "[/" <> n -> {
      n |> string.replace("]", "") |> int.parse() |> result.unwrap(0) |> Divide
    }
    "[oct]" -> Octal
    "[bksp]" -> Backspace
    "[" <> other_button -> {
      case other_button |> string.replace("]", "") |> string.split("->") {
        [from, to] -> {
          Replace(
            from |> int.parse() |> result.unwrap(0),
            to |> int.parse() |> result.unwrap(0),
          )
        }
        [n] -> {
          n |> int.parse() |> result.unwrap(0) |> Append
        }
        _ -> Nothing
      }
    }
    _ -> Nothing
  }
}
