import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result.{try}
import gleam/string

type Cmp {
  Gt
  Lt
}

type Condition {
  Condition(cmp: Cmp, than: Int)
}

type Value {
  Acc
  Raw(value: Int)
}

type Operation {
  Add
  Sub
}

type Range {
  Range(start: Int, end: Int)
}

type Instruction {
  Instruction(
    i: Int,
    left: Value,
    operation: Operation,
    right: Value,
    condition: Option(Condition),
  )
}

fn parse_int(value: String) {
  int.parse(value)
  |> result.replace_error("failed to parse int " <> value)
}

fn parse_value(value: String) {
  case value {
    "acc" -> Ok(Acc)
    _ -> {
      use value <- try(parse_int(value))

      Raw(value)
      |> Ok
    }
  }
}

fn parse_operation(value: String) {
  case value {
    "+" -> Ok(Add)
    "-" -> Ok(Sub)
    _ -> Error("invalid operator " <> value)
  }
}

fn parse_cmp(value: String) {
  case value {
    ">" -> Ok(Gt)
    "<" -> Ok(Lt)
    _ -> Error("invalid cmp " <> value)
  }
}

fn parse_instruction(line: String, i: Int) {
  let words =
    line
    |> string.trim
    |> string.remove_prefix("acc = ")
    |> string.split(" ")

  use #(instruction, words) <- try(case words {
    [left, op, right, ..rest] -> {
      use left <- try(parse_value(left))
      use operation <- try(parse_operation(op))
      use right <- try(parse_value(right))

      #(Instruction(i:, left:, operation:, right:, condition: None), rest)
      |> Ok
    }
    _ -> Error("invalid line, need at least 3 words: " <> line)
  })

  use condition <- try(case words {
    ["if", "acc", cmp, value] -> {
      use cmp <- try(parse_cmp(cmp))
      use than <- try(parse_int(value))

      Condition(cmp:, than:)
      |> Some
      |> Ok
    }
    [] -> Ok(None)
    _ -> Error("invalid condititon format: " <> line)
  })

  Instruction(..instruction, condition:)
  |> Ok
}

fn parse_instructions(input: String) {
  input
  |> string.trim
  |> string.split("\n")
  |> list.index_map(fn(line, i) { parse_instruction(line, i) })
  |> result.all
}

fn execute(instructions: List(Instruction), acc: Int) {
  case instructions {
    [] -> acc
    [ins, ..rest] -> {
      let should_run = case ins.condition {
        None -> True
        Some(c) ->
          case c.cmp {
            Gt -> acc > c.than
            Lt -> acc < c.than
          }
      }

      let acc = case should_run {
        False -> acc
        True -> {
          let left = case ins.left {
            Acc -> acc
            Raw(value) -> value
          }

          let right = case ins.right {
            Acc -> acc
            Raw(value) -> value
          }

          case ins.operation {
            Add -> left + right
            Sub -> left - right
          }
        }
      }

      execute(rest, acc)
    }
  }
}

fn reverse(instructions: List(Instruction), accs: List(Int)) -> List(Int) {
  case instructions {
    [] -> accs
    [ins, ..rest] -> {
      accs
      |> list.flat_map(fn(acc) {
        let previous = case ins.operation, ins.left, ins.right {
          Add, Acc, Raw(value) -> acc - value
          Add, Raw(value), Acc -> value + acc
          Sub, Acc, Raw(value) -> acc + value
          Sub, Raw(value), Acc -> value - acc
          _, _, _ -> panic as "this should not be possible"
        }

        case ins.condition {
          None -> [previous]
          Some(c) -> {
            let previous_can = case c.cmp {
              Gt -> previous > c.than
              Lt -> previous < c.than
            }

            let current_can = case c.cmp {
              Gt -> acc <= c.than
              Lt -> acc >= c.than
            }

            case previous_can, current_can {
              True, True -> [previous, acc]
              False, True -> [acc]
              True, False -> [previous]
              _, _ -> []
            }
          }
        }
      })
      |> list.unique
      |> list.sort(int.compare)
      |> echo
      |> reverse(rest, _)
    }
  }
}

pub fn main(input: String) -> Result(Nil, String) {
  use instructions <- try(
    input
    |> parse_instructions,
  )

  let id = 2026

  // execute(instructions, id)
  // |> int.to_string
  // |> io.println

  reverse(instructions |> list.reverse, [id])
  |> list.unique
  |> list.sort(int.compare)
  |> echo

  Ok(Nil)
}
