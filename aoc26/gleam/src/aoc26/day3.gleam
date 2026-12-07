import gleam/dict
import gleam/int
import gleam/list
import gleam/string

type Grid =
  dict.Dict(#(Int, Int), String)

pub fn part_1(input: String) -> Int {
  let #(grid, size) = parse(input)
  dict.fold(grid, 0, fn(acc, key, _value) {
    acc + squares_here(grid, key, size)
  })
}

pub fn part_2(_input: String) -> Int {
  0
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
