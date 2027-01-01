import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/result
import gleam/set.{type Set}
import gleam/string

type Direction {
  Up
  Right
  Left
  Down
}

type Node {
  Obstruction
  Damaged
  Vertical
  Horizontal
  CornerF
  Corner7
  CornerL
  CornerJ
}

type Point {
  Point(y: Int, x: Int)
}

type Nodes =
  Dict(Point, Node)

type Edges =
  Dict(Point, Set(Direction))

type Graph {
  Graph(nodes: Nodes, edges: Edges, damaged: Int)
}

fn get_opposite(direction: Direction) -> Direction {
  case direction {
    Up -> Down
    Down -> Up
    Left -> Right
    Right -> Left
  }
}

fn get_offset(direction: Direction) -> Point {
  case direction {
    Up -> Point(-1, 0)
    Down -> Point(1, 0)
    Right -> Point(0, 1)
    Left -> Point(0, -1)
  }
}

fn get_shapes(strict strict: Bool) -> Dict(Node, Set(Direction)) {
  [
    #(Vertical, [Up, Down]),
    #(Horizontal, [Left, Right]),
    #(CornerF, [Right, Down]),
    #(Corner7, [Left, Down]),
    #(CornerL, [Up, Right]),
    #(CornerJ, [Up, Left]),
    #(Damaged, case strict {
      True -> []
      False -> [Up, Down, Left, Right]
    }),
  ]
  |> list.map(fn(t) { #(t.0, set.from_list(t.1)) })
  |> dict.from_list
}

fn get_shape(node: Node, strict strict: Bool) -> Set(Direction) {
  get_shapes(strict:)
  |> dict.get(node)
  |> result.unwrap(set.new())
}

fn identify_node(directions: Set(Direction)) -> Result(Node, Nil) {
  get_shapes(strict: True)
  |> dict.to_list
  |> list.map(fn(t) { #(t.1, t.0) })
  |> dict.from_list
  |> dict.get(directions)
}

fn parse_graph(input: String) -> Graph {
  let nodes =
    input
    |> parse_nodes

  let damaged =
    nodes
    |> dict.filter(fn(_, value) { value == Damaged })
    |> dict.size

  let edges =
    nodes
    |> init_edges

  Graph(nodes:, edges:, damaged:)
  |> update_edges
}

fn init_edges(nodes: Nodes) -> Edges {
  nodes
  |> dict.map_values(fn(point, _) {
    [Up, Down, Right, Left]
    |> list.filter(fn(dir) {
      let off = get_offset(dir)
      let neighbor = Point(y: point.y + off.y, x: point.x + off.x)
      let tile =
        nodes
        |> dict.get(neighbor)
        |> result.unwrap(Obstruction)

      tile != Obstruction
    })
    |> set.from_list
  })
}

fn graph_score(graph: Graph) -> Int {
  graph.nodes
  |> dict.map_values(fn(point, node) {
    let base = case node {
      Vertical -> 2
      Horizontal -> 3
      CornerF -> 5
      Corner7 -> 7
      CornerL -> 11
      CornerJ -> 13
      _ -> 0
    }

    base * { 1 + point.y + { point.x * 1000 } }
  })
  |> dict.values
  |> int.sum
}

fn parse_nodes(input: String) -> Nodes {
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

      #(Point(y:, x:), tile)
    })
  })
  |> list.flatten
  |> dict.from_list
}

fn get_neighbors(graph: Graph, point: Point, strict strict: Bool) {
  [Up, Down, Left, Right]
  |> set.from_list
  |> set.filter(fn(dir) {
    let off = get_offset(dir)

    graph.nodes
    |> dict.get(Point(y: point.y + off.y, x: point.x + off.x))
    |> result.unwrap(Obstruction)
    |> get_shape(strict:)
    |> set.map(get_opposite)
    |> set.contains(dir)
  })
}

fn update_edges(graph: Graph) {
  graph.nodes
  |> dict.fold(graph, fn(graph, point, node) {
    update_edges_for_node(graph, point, node)
  })
}

fn update_edges_for_node(graph: Graph, point: Point, node: Node) {
  use <- bool.guard(node == Obstruction || node == Damaged, graph)

  let openings = get_shape(node, strict: True)

  let edges =
    graph.edges
    |> dict.insert(point, openings)

  let edges =
    openings
    |> set.to_list
    |> list.map(get_opposite)
    |> list.fold(edges, fn(edges, dir) {
      let off = get_offset(dir)
      let neighbor = Point(y: point.y + off.y, x: point.x + off.x)
      let node =
        graph.nodes
        |> dict.get(neighbor)
        |> result.unwrap(Obstruction)

      use <- bool.guard(node == Obstruction, edges)

      edges
      |> dict.get(neighbor)
      |> result.unwrap(set.new())
      |> set.delete(get_opposite(dir))
      |> dict.insert(edges, neighbor, _)
    })

  Graph(..graph, edges:)
}

fn replace_damaged_tiles(graph before: Graph) {
  let after =
    before.nodes
    |> dict.filter(fn(_, value) { value == Damaged })
    |> dict.keys
    |> list.fold(before, fn(graph, point) {
      let node =
        get_neighbors(graph, point, strict: False)
        |> identify_node

      let node = case node {
        Error(_) ->
          get_neighbors(graph, point, strict: True)
          |> identify_node
        node -> node
      }

      case node {
        Error(_) -> graph
        Ok(node) if node == Damaged -> graph
        Ok(node) ->
          Graph(
            ..graph,
            nodes: graph.nodes
              |> dict.insert(point, node),
            damaged: graph.damaged - 1,
          )
      }
    })

  use <- bool.guard(before.damaged == after.damaged, after)

  after
  |> replace_damaged_tiles
}

fn echo_graph(graph: Graph) -> Graph {
  graph.nodes
  |> dict.to_list
  |> list.group(fn(entry) {
    let #(point, _) = entry
    point.y
  })
  |> dict.to_list
  |> list.sort(fn(a, b) { int.compare(a.0, b.0) })
  |> list.each(fn(a) {
    a.1
    |> list.sort(fn(a, b) { int.compare(a.0.x, b.0.x) })
    |> list.map(fn(a) {
      case a.1 {
        Obstruction -> "#"
        Damaged -> "."
        Vertical -> "|"
        Horizontal -> "-"
        CornerF -> "F"
        Corner7 -> "7"
        CornerJ -> "J"
        CornerL -> "L"
      }
    })
    |> string.join("")
    |> io.println
  })

  io.println("")

  graph
}

fn fill_graph(graph: Graph, damaged: List(Point)) {
  todo
}

pub fn main(input: String) -> Result(Nil, String) {
  let graph =
    parse_graph(input)
    |> echo_graph

  graph.damaged |> echo

  let graph =
    graph
    |> replace_damaged_tiles
    |> echo_graph

  graph.damaged |> echo

  graph
  |> graph_score
  |> echo

  Ok(Nil)
}
