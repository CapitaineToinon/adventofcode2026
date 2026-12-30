import gleam/bool
import gleam/int
import gleam/io
import gleam/list
import gleam/result.{try}
import gleam/set.{type Set}
import gleam/string

type Button {
  Number(digit: Int)
  Multiply(by: Int)
  Divide(by: Int)
  Replace(from: String, to: String)
  Octal
  RightShift
}

fn parse_int(input: String) -> Result(Int, String) {
  input
  |> int.parse
  |> result.replace_error("failed to parse int: " <> input)
}

fn parse_input(
  input: List(String),
  buttons: List(Button),
) -> Result(List(Button), String) {
  let next = fn(button: Button, input: List(String)) -> Result(
    List(Button),
    String,
  ) {
    [button, ..buttons]
    |> parse_input(input, _)
  }

  case input {
    ["[", digit, "]", ..rest] -> {
      use digit <- try(parse_int(digit))
      Number(digit) |> next(rest)
    }
    ["[", "*", digit, "]", ..rest] -> {
      use digit <- try(parse_int(digit))
      Multiply(digit) |> next(rest)
    }
    ["[", "/", digit, "]", ..rest] -> {
      use digit <- try(parse_int(digit))
      Divide(digit) |> next(rest)
    }
    ["[", a, "-", ">", b, "]", ..rest] -> {
      Replace(a, b) |> next(rest)
    }
    ["[", "o", "c", "t", "]", ..rest] -> {
      Octal |> next(rest)
    }
    ["[", "b", "k", "s", "p", "]", ..rest] -> {
      RightShift |> next(rest)
    }
    [_, ..rest] -> parse_input(rest, buttons)
    _ -> Ok(buttons)
  }
}

fn press(button, state: Int) -> Int {
  case button {
    Number(a) -> { state * 10 } + a
    Multiply(a) -> state * a
    Divide(a) -> state / a
    RightShift -> state / 10
    Replace(from, to) -> {
      state
      |> int.to_string
      |> string.to_graphemes
      |> list.map(fn(char) {
        case char {
          c if c == from -> to
          _ -> char
        }
      })
      |> string.join("")
      |> parse_int
      |> result.unwrap(0)
    }
    Octal ->
      state
      |> int.to_base8
      |> parse_int
      |> result.unwrap(0)
  }
}

fn presses(
  buttons: List(Button),
  state: Int,
  depth: Int,
  values: Set(Int),
  is_valid: fn(Int, Int, Set(Int)) -> Bool,
) {
  buttons
  |> list.fold(values, fn(values, button) {
    let next = press(button, state)

    use <- bool.guard(next == state, values)
    use <- bool.guard(bool.negate(is_valid(depth, next, values)), values)

    let values =
      values
      |> set.insert(next)

    let depth = depth + 1

    presses(buttons, next, depth, values, is_valid)
  })
}

fn part_one(depth: Int, _state: Int, _values: Set(Int)) -> Bool {
  depth < 3
}

fn part_two(_depth: Int, state: Int, values: Set(Int)) -> Bool {
  state < 10_000 && bool.negate(set.contains(values, state))
}

fn solve(buttons: List(Button), is_valid: fn(Int, Int, Set(Int)) -> Bool) {
  presses(buttons, 0, 0, set.new(), is_valid)
  |> set.fold(0, fn(acc, value) { acc + value })
}

pub fn main(input: String) -> Result(Nil, String) {
  use buttons <- try(parse_input(string.to_graphemes(input), []))

  buttons
  |> solve(part_one)
  |> int.to_string
  |> io.println

  buttons
  |> solve(part_two)
  |> int.to_string
  |> io.println

  Ok(Nil)
}
