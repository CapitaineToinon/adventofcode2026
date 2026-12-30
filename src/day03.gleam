import gleam/int
import gleam/io
import gleam/list
import gleam/set
import gleam/string

fn get_tree_coordinates(input: String) -> List(#(Int, Int)) {
  input
  |> string.trim
  |> string.split("\n")
  |> list.map(string.to_graphemes)
  |> list.index_map(fn(row, y) {
    row
    |> list.index_map(fn(char, x) { #(char, #(y, x)) })
    |> list.filter_map(fn(item) {
      case item.0 {
        "#" -> Ok(item.1)
        _ -> Error("empty cell")
      }
    })
  })
  |> list.flatten
}

fn get_max(points: List(#(Int, Int))) -> Int {
  points
  |> list.fold(0, fn(acc, point) {
    acc
    |> int.max(point.0)
    |> int.max(point.1)
  })
}

fn create_rotated_offsets(size: Int) -> List(#(Int, Int)) {
  int.range(1, size, [], list.prepend)
  |> list.map(fn(off) { #(off, size - off) })
}

fn create_aligned_offsets(size: Int) -> List(#(Int, Int)) {
  [#(0, size)]
}

fn create_square(a: #(Int, Int), offset: #(Int, Int)) -> List(#(Int, Int)) {
  let #(dy, dx) = offset

  let b = #(a.0 + dy, a.1 + dx)
  let c = #(b.0 + dx, b.1 - dy)
  let d = #(c.0 - dy, c.1 - dx)

  [a, b, c, d]
}

fn count_squares(
  points: List(#(Int, Int)),
  max: Int,
  create_offsets: fn(Int) -> List(#(Int, Int)),
) -> Int {
  let unique = points |> set.from_list

  points
  |> list.fold(0, fn(total, a) {
    int.range(1, max + 1, [], list.prepend)
    |> list.fold(total, fn(total, size) {
      create_offsets(size)
      |> list.fold(total, fn(total, offset) {
        case
          create_square(a, offset)
          |> list.all(set.contains(unique, _))
        {
          True -> total + 1
          _ -> total
        }
      })
    })
  })
}

pub fn main(input: String) -> Result(Nil, String) {
  let points =
    input
    |> get_tree_coordinates

  let max = get_max(points)

  let part_one =
    points
    |> count_squares(max, create_aligned_offsets)

  part_one
  |> int.to_string
  |> io.println

  points
  |> count_squares(max, create_rotated_offsets)
  |> int.add(part_one)
  |> int.to_string
  |> io.println

  Ok(Nil)
}
