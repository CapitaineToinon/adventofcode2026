import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/result.{try}
import gleam/set.{type Set}
import gleam/string

const pretty = True

type Direction {
  Above
  Right
  Left
  Below
}

type Tile {
  Obstruction
  Damaged
  Vertical
  Horizontal
  CornerF
  Corner7
  CornerL
  CornerJ
}

type Board =
  Dict(#(Int, Int), Tile)

fn parse(input: String) -> Board {
  input
  |> string.trim
  |> string.split("\n")
  |> list.index_map(fn(row, y) {
    row
    |> string.to_graphemes
    |> list.index_map(fn(char, x) {
      let tile = case char {
        "|" -> Vertical
        "-" -> Horizontal
        "F" -> CornerF
        "7" -> Corner7
        "L" -> CornerL
        "J" -> CornerJ
        "." -> Damaged
        _ -> Obstruction
      }

      #(#(y, x), tile)
    })
  })
  |> list.flatten
  |> dict.from_list
}

fn direction_cmp(a: Direction, b: Direction) {
  int.compare(get_order(a), get_order(b))
}

fn get_order(direction: Direction) {
  case direction {
    Above -> 1
    Right -> 2
    Below -> 3
    Left -> 4
  }
}

fn get_offset(direction: Direction) -> #(Int, Int) {
  case direction {
    Above -> #(-1, 0)
    Right -> #(0, 1)
    Below -> #(1, 0)
    Left -> #(0, -1)
  }
}

fn add_offset(key a: #(Int, Int), offset b: #(Int, Int)) -> #(Int, Int) {
  #(a.0 + b.0, a.1 + b.1)
}

fn get_tile(board: Board, key: #(Int, Int)) -> Tile {
  board
  |> dict.get(key)
  |> result.unwrap(Obstruction)
}

fn get_opposite(direction: Direction) -> Direction {
  case direction {
    Above -> Below
    Right -> Left
    Below -> Above
    Left -> Right
  }
}

fn get_connections(tile: Tile) -> Set(Direction) {
  let list = case tile {
    Vertical -> [Above, Below]
    Horizontal -> [Left, Right]
    CornerF -> [Right, Below]
    Corner7 -> [Left, Below]
    CornerL -> [Above, Right]
    CornerJ -> [Above, Left]
    _ -> []
  }

  set.from_list(list)
}

fn is_connectable(tile: Tile, from: Direction, try_damaged: Bool) -> Bool {
  case tile, from {
    Vertical, Above | Vertical, Below -> True
    Horizontal, Left | Horizontal, Right -> True
    CornerF, Right | CornerF, Below -> True
    Corner7, Left | Corner7, Below -> True
    CornerJ, Above | CornerJ, Left -> True
    CornerL, Above | CornerL, Right -> True
    Damaged, _ -> try_damaged
    _, _ -> False
  }
}

fn is_obstructed(tile: Tile, from: Direction) -> Bool {
  case tile, from {
    Vertical, Left | Vertical, Right -> True
    Horizontal, Above | Horizontal, Below -> True
    CornerF, Above | CornerF, Left -> True
    Corner7, Above | Corner7, Right -> True
    CornerL, Below | CornerL, Left -> True
    CornerJ, Below | CornerJ, Right -> True
    Obstruction, _ -> True
    _, _ -> False
  }
}

fn try_add_corner(board: Board, key: #(Int, Int)) {
  let tile = get_tile(board, key)
  use <- bool.guard(tile != Damaged, board)

  let blocked =
    [Above, Right, Below, Left]
    |> list.filter(fn(direction) {
      direction
      |> get_offset
      |> add_offset(key, _)
      |> get_tile(board, _)
      |> is_obstructed(get_opposite(direction))
    })
    |> list.sort(direction_cmp)

  let tile = case blocked {
    [Above, Right] -> Corner7
    [Right, Below] -> CornerJ
    [Below, Left] -> CornerL
    [Above, Left] -> CornerF
    _ -> Damaged
  }

  board
  |> dict.insert(key, tile)
}

fn is_one_cluster(board: Board) {
  let size =
    board
    |> find_clusters
    |> dict.size

  size == 1
}

fn find_clusters(board: Board) -> Dict(Int, Set(#(Int, Int))) {
  let #(clusters, _) =
    board
    |> dict.filter(fn(_, value) {
      case value {
        Damaged | Obstruction -> False
        _ -> True
      }
    })
    |> dict.keys
    |> list.fold(#(list.new(), set.new()), fn(acc, key) {
      let #(clusters, visited) = acc

      case set.contains(visited, key) {
        True -> acc
        False -> {
          let cluster = explore_cluster(board, key, set.new())

          #([cluster, ..clusters], set.union(cluster, visited))
        }
      }
    })

  clusters
  |> list.filter(fn(cluster) {
    cluster
    |> set.is_empty
    |> bool.negate
  })
  |> list.index_map(fn(a, i) { #(i, a) })
  |> dict.from_list
}

fn explore_cluster(
  board: Board,
  key: #(Int, Int),
  cluster: Set(#(Int, Int)),
) -> Set(#(Int, Int)) {
  use <- bool.guard(set.contains(cluster, key), cluster)

  let cluster = cluster |> set.insert(key)

  [Above, Right, Below, Left]
  |> list.filter_map(fn(dir) {
    let next =
      dir
      |> get_offset
      |> add_offset(key, _)

    case get_tile(board, next) {
      Damaged | Obstruction -> Error("edge of the cluster")
      tile ->
        case is_obstructed(tile, get_opposite(dir)) {
          True -> Error("non connected pipe")
          False -> Ok(next)
        }
    }
  })
  |> list.fold(cluster, fn(acc, next) { explore_cluster(board, next, acc) })
}

fn try_add_line(board: Board, key: #(Int, Int), try_damaged: Bool) {
  let tile = get_tile(board, key)
  use <- bool.guard(tile != Damaged, board)

  let connectable =
    [Above, Right, Below, Left]
    |> list.filter(fn(direction) {
      direction
      |> get_offset
      |> add_offset(key, _)
      |> get_tile(board, _)
      |> is_connectable(get_opposite(direction), try_damaged)
    })
    |> list.sort(direction_cmp)

  let tile = case connectable {
    [Right, Left] -> Horizontal
    [Above, Below] -> Vertical
    [Above, Right] -> CornerL
    [Right, Below] -> CornerF
    [Below, Left] -> Corner7
    [Above, Left] -> CornerJ
    _ -> Damaged
  }

  board
  |> dict.insert(key, tile)
}

fn try_update(board: Board, key: #(Int, Int)) {
  board
  |> try_add_corner(key)
  |> try_add_line(key, False)
  |> try_add_line(key, True)
}

fn can_a_be_dir_to_b(center: Tile, dir: Direction, neighbor: Tile) {
  use <- bool.guard(neighbor == Damaged, True)

  let center_connections = get_connections(center)
  let neighbor_connections = get_connections(neighbor)

  let i = set.contains(center_connections, dir)
  let j = set.contains(neighbor_connections, get_opposite(dir))

  i == j
}

fn get_possible_fit(board: Board, key: #(Int, Int)) {
  let neighbors =
    [Above, Right, Below, Left]
    |> list.map(fn(direction) {
      let neighbor =
        direction
        |> get_offset
        |> add_offset(key, _)
        |> get_tile(board, _)

      #(direction, neighbor)
    })

  [Horizontal, Vertical, CornerF, CornerJ, Corner7, CornerL]
  |> list.filter(fn(center) {
    neighbors
    |> list.all(fn(neighbor) {
      let #(dir, neighbor) = neighbor
      let answer = can_a_be_dir_to_b(center, dir, neighbor)

      answer
    })
  })
}

fn count_damaged(board: Board) {
  board
  |> dict.values
  |> list.count(fn(tile) { tile == Damaged })
}

fn solve(board: Board) -> Board {
  let damaged_count = count_damaged(board)

  let next =
    board
    |> dict.keys
    |> list.fold(board, try_update)

  let damaged_count_next = count_damaged(next)

  case damaged_count_next == damaged_count {
    True -> next
    False -> next |> solve
  }
}

fn brute_force_fill(board: Board) {
  let damaged =
    board
    |> dict.filter(fn(_, value) { value == Damaged })
    |> dict.keys

  fill_board(board, damaged)
}

fn fill_board(
  board: Board,
  damaged: List(#(Int, Int)),
) -> Result(Board, String) {
  case damaged {
    [] -> board |> Ok
    [key, ..damaged] -> {
      get_possible_fit(board, key)
      |> try_candidates(board, damaged, key, _)
    }
  }
}

fn try_candidates(
  board: Board,
  damaged: List(#(Int, Int)),
  key: #(Int, Int),
  candidates: List(Tile),
) {
  case candidates {
    [] -> Error("failed to find a candidate")
    [head, ..tail] -> {
      case board |> dict.insert(key, head) |> fill_board(damaged) {
        Ok(board) -> Ok(board)
        Error(_) -> try_candidates(board, damaged, key, tail)
      }
    }
  }
}

fn tile_score(tile: Tile, y: Int, x: Int) {
  let base = case tile {
    Vertical -> 2
    Horizontal -> 3
    CornerF -> 5
    Corner7 -> 7
    CornerL -> 11
    CornerJ -> 13
    _ -> 0
  }

  base * { 1 + y + { x * 1000 } }
}

fn score(board: Board) {
  board
  |> dict.to_list
  |> list.map(fn(entry) {
    let #(key, value) = entry
    let #(y, x) = key
    tile_score(value, y, x)
  })
  |> int.sum
}

fn print(board: Board) {
  let func = case pretty {
    True -> prettyprint_tile
    False -> print_tile
  }

  board
  |> dict.to_list
  |> list.group(fn(entry) {
    let #(#(y, _), _) = entry
    y
  })
  |> dict.to_list
  |> list.sort(fn(a, b) {
    let #(ya, _) = a
    let #(yb, _) = b

    int.compare(ya, yb)
  })
  |> list.each(fn(row) {
    let #(_, elements) = row

    elements
    |> list.sort(fn(a, b) {
      let #(#(_, xa), _) = a
      let #(#(_, xb), _) = b

      int.compare(xa, xb)
    })
    |> list.map(fn(entry) {
      let #(#(_, _), tile) = entry

      func(tile)
    })
    |> string.join("")
    |> io.println
  })

  io.println("       ")

  board
}

fn print_tile(tile) {
  case tile {
    Obstruction -> "#"
    Vertical -> "|"
    Horizontal -> "-"
    CornerF -> "F"
    Corner7 -> "7"
    CornerL -> "L"
    CornerJ -> "J"
    Damaged -> "."
  }
}

fn prettyprint_tile(tile) {
  case tile {
    Vertical -> "│"
    Horizontal -> "─"
    CornerF -> "┌"
    Corner7 -> "┐"
    CornerL -> "└"
    CornerJ -> "┘"
    _ -> print_tile(tile)
  }
}

pub fn main(input: String) -> Result(Nil, String) {
  let solved =
    parse(input)
    |> solve
    |> print

  solved
  |> score
  |> int.to_string
  |> io.println

  // solved
  // |> dict.filter(fn(_, value) { value == Damaged })
  // |> dict.keys
  // |> list.map(fn(key) { get_possible_fit(solved, key) |> list.length })
  // |> echo
  // |> list.fold(1, fn(acc, len) { acc * len })
  // |> echo

  use complete <- try(
    solved
    |> brute_force_fill,
  )

  complete
  |> print
  |> score
  |> int.to_string
  |> io.println

  Ok(Nil)
}
