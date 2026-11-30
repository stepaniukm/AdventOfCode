import gleam/dict
import gleam/list
import gleam/option
import gleam/result
import gleam/set
import gleam/string

pub fn part1(input: List(String)) -> Int {
  let graph =
    input
    |> list.fold(dict.new(), fn(acc, line) {
      let parts = line |> string.split(":")
      let node = parts |> list.first |> result.unwrap("")
      let edges =
        parts
        |> list.last
        |> result.unwrap("")
        |> string.trim
        |> string.split(" ")
        |> list.map(fn(e) { e |> string.trim() })

      dict.insert(acc, node, edges)
    })

  echo graph

  let all_paths =
    get_all_paths(graph, "you", "you", "out", set.new(), option.None)

  all_paths |> set.size
}

pub fn part2(input: List(String)) -> Int {
  let graph =
    input
    |> list.fold(dict.new(), fn(acc, line) {
      let parts = line |> string.split(":")
      let node = parts |> list.first |> result.unwrap("")
      let edges =
        parts
        |> list.last
        |> result.unwrap("")
        |> string.trim
        |> string.split(" ")
        |> list.map(fn(e) { e |> string.trim() })

      dict.insert(acc, node, edges)
    })

  let encoded_graph = encode_graph(graph)

  echo encoded_graph

  0

//   let paths =
//     get_all_paths(
//       graph,
//       "svr",
//       "svr",
//       "out",
//       set.new(),
//       option.Some(set.from_list(["dac", "fft"])),
//     )
//
//   paths |> set.size
}

pub fn encode_graph(graph: dict.Dict(String, List(String))) -> dict.Dict(Int, List(Int)) {
  let node_to_int =
    graph
    |> dict.keys
    |> list.sort(fn(a, b) { string.compare(a, b) })
    |> list.fold(dict.new(), fn(acc, node) {
      let index = acc |> dict.size
      dict.insert(acc, node, index)
    })

  let encoded =
    graph
    |> dict.to_list
    |> list.map(fn(a) {
      let #(node, edges) = a
      let node_index = node_to_int |> dict.get(node) |> result.unwrap(0)
      let edge_indices = edges |> list.map(fn(edge) { node_to_int |> dict.get(edge) |> result.unwrap(0)})

      #(node_index, edge_indices)
    })
    |> dict.from_list

    encoded
}

pub fn decode_graph(encoded: dict.Dict(Int, List(Int)), int_to_node: dict.Dict(Int, String)) -> dict.Dict(String, List(String)) {
  let decoded =
    encoded
    |> dict.to_list
    |> list.map(fn(a) {
      let #(node_index, edge_indices) = a
      let node = int_to_node |> dict.get(node_index) |> result.unwrap("")
      let edges = edge_indices |> list.map(fn(edge_index) { int_to_node |> dict.get(edge_index) |> result.unwrap("") })

      #(node, edges)
    })
    |> dict.from_list

  decoded
}

fn get_all_paths(
  graph: dict.Dict(String, List(String)),
  current: String,
  path: String,
  end: String,
  processed: set.Set(String),
  requirements: option.Option(set.Set(String)),
) -> set.Set(String) {
  echo path
  case current == end {
    True -> {
      case requirements {
        option.Some(reqs) -> {
          case set.is_subset(reqs, processed) {
            True -> {
              echo "Found path: " <> path
              set.new() |> set.insert(path)
            }
            False -> set.new()
          }
        }
        option.None -> {
          echo "Found path: " <> path
          set.new() |> set.insert(path)
        }
      }
    }
    False -> {
      let neighbors = graph |> dict.get(current) |> result.unwrap([])
      let new_set =
        neighbors
        |> list.fold(set.new(), fn(acc, neighbor) {
          case set.contains(processed, neighbor) {
            True -> acc
            False -> {
              let new_path = path <> "->" <> neighbor
              let new_processed = processed |> set.insert(neighbor)
              let paths =
                get_all_paths(
                  graph,
                  neighbor,
                  new_path,
                  end,
                  new_processed,
                  requirements,
                )
              set.union(acc, paths)
            }
          }
        })
      new_set
    }
  }
}
