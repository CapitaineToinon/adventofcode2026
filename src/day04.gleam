import gleam/int
import gleam/io
import gleam/list
import gleam/string

fn all_same(elements: List(a)) -> Bool {
  case elements {
    [] -> True
    [a, ..rest] -> list.all(rest, fn(el) { el == a })
  }
}

fn solve(barcode: String) -> Int {
  solve_rec(barcode |> string.to_graphemes, 1)
}

fn solve_rec(barcode: List(String), size: Int) {
  case
    barcode
    |> list.sized_chunk(size)
    |> list.transpose
    |> list.all(fn(group) {
      group
      |> list.filter(fn(char) { char != "?" })
      |> all_same
    })
  {
    True -> size
    False -> solve_rec(barcode, size + 1)
  }
}

pub fn main(input: String) -> Result(Nil, String) {
  let barcodes =
    input
    |> string.trim
    |> string.split("\n")

  barcodes
  |> list.map(solve)
  |> int.sum
  |> int.to_string
  |> io.println

  barcodes
  |> string.join("")
  |> solve
  |> int.to_string
  |> io.println

  Ok(Nil)
}
