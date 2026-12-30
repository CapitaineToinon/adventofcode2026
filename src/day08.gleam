import gleam/bool
import gleam/float
import gleam/int
import gleam/io
import gleam/list
import gleam/result.{try}
import gleam/string

fn parse_int(input: String) -> Result(Int, String) {
  input
  |> int.parse
  |> result.replace_error("failed to parse int")
}

fn pop_last_word(input: String) -> Result(String, String) {
  input
  |> string.split(" ")
  |> list.last
  |> result.replace_error("failed to pop last word")
}

fn to_truple(list: List(String)) -> Result(#(String, String, String), String) {
  case list {
    [a, b, c] -> Ok(#(a, b, c))
    _ -> Error("invalid list, expected three items")
  }
}

fn parse_input(input: String) -> Result(#(String, Int, Int), String) {
  use lines <- try(
    input
    |> string.trim
    |> string.split("\n")
    |> list.map(pop_last_word)
    |> result.all,
  )

  use #(seed, start, length) <- try(to_truple(lines))
  use start <- try(parse_int(start))
  use length <- try(parse_int(length))

  #(seed, start, length)
  |> Ok
}

fn sum(n: Int) -> Int {
  { n * { n + 1 } } / 2
}

/// from https://math.stackexchange.com/questions/2041988/how-to-get-inverse-of-formula-for-sum-of-integers-from-1-to-n
fn sum_reverse(m) -> Int {
  { m * 2 } + { 1 / 4 }
  |> int.square_root
  |> result.unwrap(0.5)
  |> float.subtract(0.5)
  |> float.floor
  |> float.round
  |> int.add(1)
}

fn get_char(seed: String, index: Int) -> String {
  let len = string.length(seed)

  use <- bool.lazy_guard(index < len, fn() {
    seed
    |> string.slice(index, 1)
  })

  let group_size = sum_reverse(index - len + 1)
  let group_start = len + sum(group_size - 1)
  let char_position = index - group_start
  let char_position_inverted = group_size - { char_position + 1 } - 1
  let next = group_size + char_position_inverted

  get_char(seed, next)
}

fn solve(seed: String, start: Int, length: Int) -> String {
  int.range(start - 1, start - 1 + length, [], list.prepend)
  |> list.map(get_char(seed, _))
  |> list.reverse
  |> string.join("")
}

pub fn main(input: String) -> Result(Nil, String) {
  use #(seed, start, length) <- try(parse_input(input))

  solve(seed, start, length)
  |> io.println

  solve(seed, start + 100_000_000_000_000, length)
  |> io.println

  Ok(Nil)
}
