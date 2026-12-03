import gleam/dict
import gleam/int
import gleam/list
import gleam/string

type Grid =
  dict.Dict(#(Int, Int), String)

pub fn part_1(input: String) -> Int {
  let #(grid, size) = parse(input)
  count_squares(grid, #(0, 0), size)
}

pub fn part_2(input: String) -> Int {
  0
}

pub fn count_squares(grid: Grid, at: #(Int, Int), size: #(Int, Int)) -> Int {
  let #(x, y) = at
  let #(max_x, max_y) = size
  case max_x - x, max_y - y {
    n, m if n <= 1 || m <= 1 -> 0
    _, _ -> {
      squares_here(grid, at, size)
      + count_squares(grid, #(x + 1, y), size)
      + count_squares(grid, #(x, y + 1), size)
      - count_squares(grid, #(x + 1, y + 1), size)
    }
  }
}

pub fn squares_here(grid: Grid, at: #(Int, Int), size: #(Int, Int)) -> Int {
  case dict.get(grid, at) {
    Ok("#") -> {
      let #(x, y) = at
      let #(max_x, max_y) = size
      int.range(1, int.max(max_x, max_y) - int.min(x, y), 0, fn(acc, i) {
        case
          dict.get(grid, #(x + i, y)),
          dict.get(grid, #(x, y + i)),
          dict.get(grid, #(x + i, y + i))
        {
          Ok("#"), Ok("#"), Ok("#") -> acc + 1
          _, _, _ -> acc
        }
      })
    }
    _ -> 0
  }
}

pub fn parse(input: String) -> #(dict.Dict(#(Int, Int), String), #(Int, Int)) {
  list.index_fold(
    string.split(string.trim(input), on: "\n"),
    from: #(dict.new(), #(0, 0)),
    with: fn(acc, row, row_index) {
      list.index_fold(
        string.split(string.trim(row), on: ""),
        from: acc,
        with: fn(inner_acc, cell, column_index) {
          let #(grid, _) = inner_acc
          #(
            dict.insert(grid, #(row_index, column_index), cell),
            #(row_index + 1, column_index + 1),
          )
        },
      )
    },
  )
}
