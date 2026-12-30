import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/order
import gleam/result.{replace_error, try}
import gleam/set.{type Set}
import gleam/string

// A is at 0,0
// D is at 2,0
//
// A is between B and C
// D is between B and E
// C is between D and E
//
// ---
//
// A is at 0,0
// A is between SHOVEL and X
// SHOVEL is 10,10 from X
//
// ---
//
// A is at 0,0
// A is between B and F
// C is +1,+1 from B
// D is between C and E
// E = +1,+1 from F

type Location {
  Absolute(x: Int, y: Int)
  Relative(dx: Int, dy: Int, from: String)
  Between(a: String, b: String)
  Aligned(from: String, to: String)
}

type Pair =
  #(Int, Int)

type Graph =
  Dict(String, List(Location))

fn midpoint(a: Pair, b: Pair) -> Pair {
  #({ a.0 + b.0 } / 2, { a.1 + b.1 } / 2)
}

fn get_weight(location: Location) -> Int {
  case location {
    Absolute(_, _) -> 0
    Relative(_, _, _) -> 1
    Between(_, _) -> 2
    Aligned(_, _) -> 3
  }
}

fn pair_to_string(coord: Pair) -> String {
  int.to_string(coord.0) <> "," <> int.to_string(coord.1)
}

fn parse_int(int: String) -> Result(Int, String) {
  int.parse(int)
  |> replace_error("invalid int " <> int)
}

fn parse_pair(coordinates: String) -> Result(Pair, String) {
  use #(x, y) <- try(
    string.split_once(coordinates, ",")
    |> replace_error("invalid coordinate"),
  )

  use x <- try(parse_int(x))
  use y <- try(parse_int(y))

  Ok(#(x, y))
}

fn parse_locations(input: String) -> Result(Graph, String) {
  use entries <- try(
    input
    |> string.trim
    |> string.split("\n")
    |> list.map(parse_location)
    |> result.all,
  )

  entries
  |> list.flatten
  |> list.fold(dict.new(), fn(acc, entry) {
    let #(key, value) = entry

    acc
    |> dict.upsert(key, fn(list) {
      case list {
        Some(list) -> list |> list.prepend(value)
        None -> [value]
      }
    })
  })
  |> Ok
}

fn parse_location(line: String) -> Result(List(#(String, Location)), String) {
  case line |> string.split(" ") {
    [location, "is", "at", coordinates] -> {
      use #(x, y) <- try(parse_pair(coordinates))

      [#(location, Absolute(x, y))]
      |> Ok
    }
    [a, "is", coordinates, "from", b] -> {
      use #(x, y) <- try(parse_pair(coordinates))

      [
        #(a, Relative(x, y, b)),
        #(b, Relative(-x, -y, a)),
      ]
      |> Ok
    }
    [left, "is", "between", middle, "and", right] -> {
      [
        #(middle, Between(left, right)),
        #(right, Aligned(left, middle)),
        #(left, Aligned(right, middle)),
      ]
      |> Ok
    }
    _ -> Error("invalid line: " <> line)
  }
}

fn find_path(
  graph: Graph,
  start: String,
  path: List(String),
) -> Result(#(Int, Int), String) {
  use locations <- try(
    graph
    |> dict.get(start)
    |> replace_error("failed to find node " <> start),
  )

  let locations =
    locations
    |> list.sort(fn(a, b) { int.compare(get_weight(a), get_weight(b)) })

  use <- bool.guard(
    list.find(path, fn(el) { el == start }) |> result.is_ok(),
    Error("Looping"),
  )

  let path = path |> list.prepend(start)

  locations
  |> list.map(fn(location) {
    case location {
      Absolute(x, y) -> {
        path
        |> list.reverse
        |> list.intersperse("->")
        |> string.join("")
        |> io.println

        Ok(#(x, y))
      }
      Relative(dx, dy, to) -> {
        use #(x, y) <- try(find_path(graph, to, path))

        #(x + dx, y + dy)
        |> Ok
      }
      Between(left, right) -> {
        use a <- try(find_path(graph, left, path))
        use b <- try(find_path(graph, right, path))

        midpoint(a, b)
        |> Ok
      }
      Aligned(start, end) -> {
        use a <- try(find_path(graph, start, path))
        use b <- try(find_path(graph, end, path))

        midpoint(a, b)
        |> Ok
      }
    }
  })
  |> list.find(result.is_ok)
  |> result.unwrap(Error("failed to find solution"))
}

pub fn main(input: String) -> Result(Nil, String) {
  use graph <- try(parse_locations(input))

  let coord_to_name =
    graph
    |> dict.keys
    |> list.fold(dict.new(), fn(acc, name) {
      case find_path(graph, name, []) {
        Ok(coord) -> acc |> dict.insert(coord, name)
        _ -> acc
      }
    })
    |> echo

  let name_to_coord =
    coord_to_name
    |> dict.to_list
    |> list.fold(dict.new(), fn(acc, entry) {
      let #(coord, name) = entry
      acc |> dict.insert(name, coord)
    })

  let graph =
    name_to_coord
    |> dict.to_list
    |> list.combination_pairs
    |> list.filter_map(fn(pair) {
      let #(#(name_a, coord_a), #(name_b, coord_b)) = pair

      let midpoint = midpoint(coord_a, coord_b)

      case dict.get(coord_to_name, midpoint) {
        Ok(name) -> {
          Ok(#(name_a, name, name_b) |> echo)
        }
        _ -> Error("skipping")
      }
    })
    |> list.map(fn(entry) {
      let #(left, middle, right) = entry

      [
        #(middle, Between(left, right)),
      ]
    })
    |> list.flatten
    |> list.fold(graph, fn(acc, entry) {
      let #(key, value) = entry

      acc
      |> dict.upsert(key, fn(maybe) {
        case maybe {
          Some(existing) -> {
            let next =
              existing
              |> list.prepend(value)
              |> set.from_list
              |> set.to_list

            case list.length(existing) != list.length(next) {
              True -> {
                echo existing
                echo next
                Nil
              }
              False -> {
                Nil
              }
            }

            next
          }
          None -> [value]
        }
      })
    })

  find_path(graph, "X", [])
  |> echo

  Ok(Nil)
}
