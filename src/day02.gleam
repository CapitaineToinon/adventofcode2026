import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

const pattern = [
  #("r", 0),
  #("o", 1),
  #("y", 2),
  #("g", 3),
  #("b", 4),
  #("v", 5),
]

fn increment(value: Option(Int)) -> Int {
  case value {
    Some(i) -> i + 1
    None -> 1
  }
}

fn decrement(value: Option(Int)) -> Int {
  case value {
    Some(i) if i > 0 -> i - 1
    _ -> 0
  }
}

fn parse_input(input: String) -> Result(List(Int), String) {
  input
  |> string.trim
  |> string.to_graphemes
  |> list.map(fn(char) {
    pattern
    |> list.key_find(char)
    |> result.replace_error("failed to find character " <> char)
  })
  |> result.all
}

fn distance(program: List(Int), length: Int) -> Int {
  distance_rec(program, length, 0, 0)
}

fn distance_rec(program: List(Int), length: Int, head: Int, total: Int) -> Int {
  case program {
    [] -> total
    [next, ..rest] -> {
      let jump = case head, next {
        a, b if a < b -> b - a
        a, b -> { b + length } - a
      }

      distance_rec(rest, length, next, total + jump)
    }
  }
}

fn count_occurances(program: List(Int)) -> Dict(Int, Int) {
  program
  |> list.fold(dict.new(), fn(dict, i) {
    dict
    |> dict.upsert(i, increment)
  })
}

fn create_best(program: List(Int), length: Int) -> Int {
  program
  |> count_occurances
  |> create_best_rec(length, 0, 0)
}

fn create_best_rec(
  program: Dict(Int, Int),
  length: Int,
  head: Int,
  total: Int,
) -> Int {
  case try_jump(program, length, head, length) {
    None -> total
    Some(#(to, by)) -> {
      program
      |> dict.upsert(to, decrement)
      |> create_best_rec(length, to, total + by)
    }
  }
}

fn try_jump(
  program: Dict(Int, Int),
  length: Int,
  from: Int,
  by: Int,
) -> Option(#(Int, Int)) {
  use <- bool.guard(by < 1, None)

  let to = { from + by } % length

  case dict.get(program, to) {
    Ok(i) if i > 0 -> Some(#(to, by))
    _ -> try_jump(program, length, from, by - 1)
  }
}

pub fn main(input: String) -> Result(Nil, String) {
  let length = pattern |> list.length

  use program <- result.try(
    input
    |> parse_input,
  )

  program
  |> distance(length)
  |> int.to_string
  |> io.println

  program
  |> create_best(length)
  |> int.to_string
  |> io.println

  Ok(Nil)
}
