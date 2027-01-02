import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import heap

type Tile {
  Path
  Crystal
  Robot
  Shelter
}

type Pos {
  Pos(y: Int, x: Int)
}

type Region =
  Dict(Pos, Tile)

const directions = [
  Pos(-1, 0),
  Pos(0, -1),
  Pos(1, 0),
  Pos(0, 1),
]

fn list_pop_guard_lazy(
  list: List(a),
  fallback: fn() -> b,
  callback: fn(List(a), a) -> b,
) {
  case list {
    [head, ..rest] -> callback(rest, head)
    [] -> fallback()
  }
}

fn get_neighbors(pos: Pos) -> List(Pos) {
  directions
  |> list.map(pos_sum(pos, _))
}

fn pos_sum(a: Pos, b: Pos) -> Pos {
  Pos(y: a.y + b.y, x: a.x + b.x)
}

fn part_two_compare(a: #(Int, Int, List(Pos)), b: #(Int, Int, List(Pos))) {
  int.compare(a.0, b.0)
}

fn get_tile(region: Region, pos: Pos) -> Tile {
  region
  |> dict.get(pos)
  |> result.unwrap(Crystal)
}

fn parse_regions(input: String) -> List(Region) {
  input
  |> string.trim
  |> string.split("\n\n")
  |> list.map(parse_region)
}

fn parse_region(input: String) -> Region {
  input
  |> string.trim
  |> string.split("\n")
  |> list.index_map(fn(row, y) {
    row
    |> string.trim
    |> string.to_graphemes
    |> list.index_map(fn(char, x) {
      let tile = case char {
        "." -> Path
        "@" -> Robot
        "S" -> Shelter
        _ -> Crystal
      }

      #(Pos(y:, x:), tile)
    })
  })
  |> list.flatten
  |> dict.from_list
}

fn find_shelter_positions(region: Region) -> List(Pos) {
  region
  |> dict.filter(fn(_, value) { value == Shelter })
  |> dict.keys
}

fn find_robot(
  region: Region,
  queue: List(#(Int, Pos)),
  distances: Dict(Pos, Int),
  solution: Option(#(Int, Pos)),
) -> Result(#(Int, Pos, Dict(Pos, Int)), String) {
  use queue, #(i, pos) <- list_pop_guard_lazy(queue, fn() {
    case solution {
      None -> Error("failed to find a robot")
      Some(#(i, pos)) -> Ok(#(i, pos, distances))
    }
  })

  use <- bool.lazy_guard(dict.has_key(distances, pos), fn() {
    find_robot(region, queue, distances, solution)
  })

  let visited =
    distances
    |> dict.insert(pos, i)

  let current =
    region
    |> get_tile(pos)

  use <- bool.lazy_guard(current == Crystal, fn() {
    find_robot(region, queue, visited, solution)
  })

  let solution = case solution, current {
    None, Robot -> Some(#(i, pos))
    x, _ -> x
  }

  get_neighbors(pos)
  |> list.map(fn(pos) { #(i + 1, pos) })
  |> list.fold(queue, fn(queue, state) { queue |> list.prepend(state) })
  |> find_robot(region, _, visited, solution)
}

fn broadcast_robots(
  region: Region,
  queue: heap.Heap(#(Int, Int, List(Pos))),
  targets: List(Pos),
  visited: Dict(List(Pos), Int),
  distances: List(Dict(Pos, Int)),
) {
  use queue, #(_h, i, robots) <- heap.pop_guard(
    queue,
    Error("failed to find a solution"),
  )

  let finished =
    robots
    |> list.zip(targets)
    |> list.all(fn(a) { a.0 == a.1 })

  use <- bool.guard(finished, Ok(i))

  let continue = case visited |> dict.get(robots) {
    Error(_) -> True
    Ok(j) -> i < j
  }

  use <- bool.lazy_guard(bool.negate(continue), fn() {
    broadcast_robots(region, queue, targets, visited, distances)
  })

  let visited =
    visited
    |> dict.insert(robots, i)

  directions
  |> list.map(fn(off) {
    let robots =
      robots
      |> list.map(fn(pos) {
        let next_pos = pos_sum(pos, off)

        case region |> get_tile(next_pos) {
          Crystal -> pos
          _ -> next_pos
        }
      })

    let h =
      robots
      |> list.zip(distances)
      |> list.map(fn(t) {
        let #(pos, distances) = t

        distances
        |> dict.get(pos)
        |> result.unwrap(0)
      })
      |> list.reduce(int.max)
      |> result.unwrap(0)

    let i = i + 1
    #(i + h, i, robots)
  })
  |> list.fold(queue, fn(queue, state) { heap.insert(queue, state) })
  |> broadcast_robots(region, _, targets, visited, distances)
}

fn solve_region(region: Region) -> Result(#(Int, Int), String) {
  let ending_positions = find_shelter_positions(region)

  use results <- result.try(
    ending_positions
    |> list.map(fn(pos) { find_robot(region, [#(0, pos)], dict.new(), None) })
    |> result.all,
  )

  let part_one =
    results
    |> list.map(fn(robot) { robot.0 })
    |> int.sum

  let starting_positions =
    results
    |> list.map(fn(robot) { robot.1 })

  let distances =
    results
    |> list.map(fn(robot) { robot.2 })

  use part_two <- result.try(broadcast_robots(
    region,
    heap.new(part_two_compare)
      |> heap.insert(#(0, 0, starting_positions)),
    ending_positions,
    dict.new(),
    distances,
  ))

  #(part_one, part_two)
  |> Ok
}

fn solve_regions(regions: List(Region)) {
  use solutions <- result.try(
    regions
    |> list.map(solve_region)
    |> result.all,
  )

  let part_one =
    solutions
    |> list.fold(1, fn(acc, s) { acc * s.0 })

  let part_two =
    solutions
    |> list.fold(1, fn(acc, s) { acc * s.1 })

  #(part_one, part_two)
  |> Ok
}

pub fn main(input: String) -> Result(Nil, String) {
  let inputs =
    input
    |> parse_regions

  use #(part_one, part_two) <- result.try(
    inputs
    |> solve_regions,
  )

  [part_one, part_two]
  |> list.each(fn(solution) {
    solution
    |> int.to_string
    |> io.println
  })

  Ok(Nil)
}
