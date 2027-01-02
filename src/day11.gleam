import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/order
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
  Range(from: Int, to: Int)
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

fn execute_ranges(instructions: List(Instruction), ranges: List(Range)) {
  ranges
  |> list.map(fn(range) {
    int.range(range.from, range.to + 1, [], list.prepend)
    |> list.map(execute(instructions, _))
    |> list.sort(int.compare)
  })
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

fn apply_instruction(ins: Instruction, acc: Int) {
  case ins.operation, ins.left, ins.right {
    Add, Acc, Raw(value) -> acc - value
    Add, Raw(value), Acc -> value + acc
    Sub, Acc, Raw(value) -> acc + value
    Sub, Raw(value), Acc -> value - acc
    _, _, _ -> panic as "this should not be possible"
  }
}

fn unapply_range(ins: Instruction, range: Range) {
  let start = apply_instruction(ins, range.from)

  let end = case range.from == range.to {
    True -> start
    False -> apply_instruction(ins, range.to)
  }

  Range(from: start, to: end)
}

fn is_range_valid(range: Range) {
  range.from <= range.to
}

fn restrict_range(range: Range, c: Condition) {
  let restricted = case c.cmp {
    Gt -> Range(from: int.max(c.than + 1, range.from), to: range.to)
    Lt -> Range(from: range.from, to: int.min(c.than - 1, range.to))
  }

  case is_range_valid(restricted) {
    True -> Ok(restricted)
    False -> Error("range cannot survive the condition")
  }
}

fn invert_condition(condition: Condition) {
  case condition.cmp {
    Gt -> Condition(Lt, condition.than + 1)
    Lt -> Condition(Gt, condition.than - 1)
  }
}

fn sort_ranges(ranges: List(Range)) {
  ranges
  |> list.sort(fn(a, b) {
    case a |> is_range_valid {
      True -> Nil
      False -> panic as "this should not be possible sort"
    }
    case int.compare(a.from, b.from) {
      order.Eq -> int.compare(a.to, b.to)
      o -> o
    }
  })
}

fn merge_ranges(ranges: List(Range)) {
  case ranges |> sort_ranges {
    [first, second, ..ranges] -> {
      case first.to + 1 >= second.from {
        True -> {
          let merged = Range(first.from, int.max(first.to, second.to))

          case merged |> is_range_valid {
            True -> Nil
            False -> panic as "merged"
          }

          [merged, ..ranges]
          |> merge_ranges
        }
        False -> {
          [first, ..merge_ranges([second, ..ranges])]
        }
      }
    }
    rest -> rest
  }
}

fn process_range(ins: Instruction, range: Range) {
  let prerange = unapply_range(ins, range)

  case range |> is_range_valid {
    True -> Nil
    False -> panic as "can't process invalid range"
  }

  let next = case ins.condition {
    None -> [prerange]
    Some(condition) -> {
      let inverted = invert_condition(condition)

      list.new()
      |> list.prepend(restrict_range(range, inverted))
      |> list.prepend(restrict_range(prerange, condition))
      |> list.filter_map(fn(r) { r })
    }
  }

  case next {
    [] -> {
      echo #(ins, range)
      []
    }
    r -> r
  }
}

fn reverse(
  instructions: List(Instruction),
  ranges: List(Range),
) -> List(Range) {
  use <- bool.guard(ranges |> list.is_empty, ranges)

  case instructions {
    [] -> ranges
    [ins, ..rest] -> {
      ins.i |> echo
      ranges
      |> echo
      |> list.flat_map(process_range(ins, _))
      |> sort_ranges
      |> merge_ranges
      |> reverse(rest, _)
    }
  }
}

fn count(ranges: List(Range)) {
  ranges
  |> list.fold(0, fn(acc, range) { acc + { range.to - range.from + 1 } })
}

pub fn main(input: String) -> Result(Nil, String) {
  use instructions <- try(
    input
    |> parse_instructions,
  )

  // [Range(415, 415), Range(416, 416)]
  // |> sort_ranges
  // |> echo
  // |> merge_ranges
  // |> echo

  [Range(412, 412), Range(415, 415), Range(416, 416), Range(421, 421)]
  |> sort_ranges
  |> merge_ranges
  |> echo

  instructions
  |> list.reverse
  |> reverse([Range(2026, 2026)])
  |> sort_ranges
  |> merge_ranges
  |> echo
  |> count
  |> echo
  // |> execute_ranges(instructions, _)
  // |> list.flatten
  // |> echo
  // |> list.length
  // |> echo

  Ok(Nil)
}
