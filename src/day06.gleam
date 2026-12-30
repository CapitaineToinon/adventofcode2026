import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result.{replace_error, try}
import gleam/set.{type Set}
import gleam/string

const known_lights = [
  #("1", #(47, 30)),
  #("2", #(29, 59)),
  #("3", #(56, 35)),
]

fn parse_grid(input: String) -> Result(Dict(String, Set(String)), String) {
  input
  |> string.trim
  |> string.split("\n")
  |> parse_lines(dict.new())
}

fn add_connection(value: Option(Set(String)), connection: String) {
  case value {
    Some(values) -> values |> set.insert(connection)
    None -> set.from_list([connection])
  }
}

fn parse_lines(
  lines: List(String),
  output: Dict(String, Set(String)),
) -> Result(Dict(String, Set(String)), String) {
  case lines {
    [] -> Ok(output)
    [line, ..rest] -> {
      use #(from, to) <- try(
        line
        |> string.split_once("-")
        |> replace_error("invalid line " <> line),
      )

      to
      |> string.split(",")
      |> list.fold(output, fn(output, to) {
        output
        |> dict.upsert(from, add_connection(_, to))
        |> dict.upsert(to, add_connection(_, from))
      })
      |> parse_lines(rest, _)
    }
  }
}

/// Remove the outer nodes one layer at a time
/// until only one points remain. Assume a grid with
/// at most 4 connections per node.
fn find_center(grid: Dict(String, Set(String))) -> Result(String, String) {
  let candidates =
    grid
    |> dict.keys

  case candidates {
    [result] -> Ok(result)
    _ -> {
      grid
      |> dict.filter(fn(_, connections) { set.size(connections) != 4 })
      |> dict.keys
      |> list.fold(grid, fn(grid, to_remove) {
        grid
        |> dict.delete(to_remove)
        |> dict.map_values(fn(_, values) {
          values
          |> set.delete(to_remove)
        })
      })
      |> find_center
    }
  }
}

/// Given a list of currently known point, try to triangulate
/// at least <count> more points to add to the list of known points
fn add_known_points(
  known_lights: List(#(String, #(Int, Int))),
  grid: Dict(String, Set(String)),
  count: Int,
) -> List(#(String, #(Int, Int))) {
  use <- bool.guard(count <= 0, known_lights)

  let candidates =
    grid
    |> dict.keys
    |> set.from_list
    |> set.difference(
      known_lights
      |> list.map(fn(light) { light.0 })
      |> set.from_list,
    )
    |> set.to_list

  add_known_points_rec(known_lights, candidates, grid, count)
}

fn add_known_points_rec(
  known_lights: List(#(String, #(Int, Int))),
  candidates: List(String),
  grid: Dict(String, Set(String)),
  count: Int,
) -> List(#(String, #(Int, Int))) {
  use <- bool.guard(count <= 0, known_lights)

  case candidates {
    [] -> known_lights
    [id, ..rest] -> {
      case find_coordinates(grid, known_lights, id) {
        Ok(coordinate) ->
          known_lights
          |> list.prepend(#(id, coordinate))
          |> add_known_points_rec(rest, grid, count - 1)
        _ -> {
          add_known_points_rec(known_lights, rest, grid, count)
        }
      }
    }
  }
}

fn list_pop(list: List(a)) -> Result(#(a, List(a)), String) {
  case list {
    [a, ..rest] -> Ok(#(a, rest))
    _ -> Error("empty list")
  }
}

fn get_distance(
  grid: Dict(String, Set(String)),
  from: String,
  to: String,
) -> Result(Int, String) {
  get_distance_rec([#(from, 0)], set.new(), grid, to)
}

fn get_possible_coordinates(
  from: #(Int, Int),
  distance: Int,
) -> Set(#(Int, Int)) {
  let #(x, y) = from

  int.range(0, distance + 1, [], list.prepend)
  |> list.flat_map(fn(dx) {
    let dy = distance - dx
    [
      #(x + dx, y + dy),
      #(x - dx, y + dy),
      #(x + dx, y - dy),
      #(x - dx, y - dy),
    ]
  })
  |> set.from_list
}

fn get_distance_rec(
  queue: List(#(String, Int)),
  visited: Set(String),
  grid: Dict(String, Set(String)),
  to: String,
) -> Result(Int, String) {
  use #(#(node, distance), queue) <- try(
    list_pop(queue)
    |> replace_error("failed to find a path to " <> to),
  )

  use <- bool.guard(node == to, Ok(distance))

  use <- bool.lazy_guard(set.contains(visited, node), fn() {
    get_distance_rec(queue, visited, grid, to)
  })

  let visited = set.insert(visited, node)

  let queue =
    grid
    |> dict.get(node)
    |> result.unwrap(set.new())
    |> set.to_list
    |> list.map(fn(n) { #(n, distance + 1) })
    |> list.append(queue, _)

  get_distance_rec(queue, visited, grid, to)
}

fn intersect(list: List(Set(a))) -> Set(a) {
  case list {
    [] -> set.new()
    [a] -> a
    [a, b, ..rest] -> [set.intersection(a, b), ..rest] |> intersect
  }
}

fn find_coordinates(
  grid: Dict(String, Set(String)),
  known_lights: List(#(String, #(Int, Int))),
  to: String,
) -> Result(#(Int, Int), String) {
  use candidates <- try(
    known_lights
    |> list.map(fn(light) {
      let #(from, coordinate) = light
      use distance <- try(get_distance(grid, from, to))

      get_possible_coordinates(coordinate, distance)
      |> Ok
    })
    |> result.all
    |> result.map(intersect),
  )

  case candidates |> set.to_list {
    [] -> Error("coordinates not found for point " <> to)
    [a] -> Ok(a)
    _ -> Error("Multiple candidates found for point " <> to)
  }
}

pub fn main(input: String) -> Result(Nil, String) {
  use grid <- try(parse_grid(input))

  // Add more known points as the three default
  // points given are not enough to triangulate the target
  let known_lights =
    known_lights
    |> add_known_points(grid, 1)

  use part_one <- try(find_center(grid))
  use #(x, y) <- try(find_coordinates(grid, known_lights, "2026"))

  io.println(part_one)

  { int.to_string(x) <> "," <> int.to_string(y) }
  |> io.println

  Ok(Nil)
}
