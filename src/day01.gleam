import gleam/int
import gleam/io
import gleam/list
import gleam/result
import gleam/string

fn parse_int(number: String) -> Result(Int, String) {
  int.parse(number)
  |> result.replace_error("failed to parse int")
}

fn parse_ints(numbers: List(String)) -> Result(List(Int), String) {
  numbers
  |> list.map(parse_int)
  |> result.all
}

fn parse_input(input: String) -> Result(List(Int), String) {
  input
  |> string.split("\n")
  |> parse_ints
}

fn unique_sort(numbers: List(Int)) -> List(Int) {
  numbers
  |> list.unique
  |> list.map(fn(n) { #(n, list.count(numbers, fn(a) { a == n })) })
  |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
  |> list.map(fn(a) { a.0 })
}

fn multiply(numbers: List(Int)) -> Int {
  numbers
  |> list.take(3)
  |> list.fold(1, fn(acc, a) { acc * a })
}

pub fn main(input: String) -> Result(Nil, String) {
  use numbers <- result.try(parse_input(input))
  let sorted = unique_sort(numbers)

  sorted
  |> multiply
  |> int.to_string
  |> io.println

  sorted
  |> list.reverse
  |> multiply
  |> int.to_string
  |> io.println

  Ok(Nil)
}
