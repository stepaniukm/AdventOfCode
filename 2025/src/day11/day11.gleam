import gleam/dict
import gleam/int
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

  let a = "fft"
  let b = "dac"
  let count =
    paths(graph, "svr", a)
    * paths(graph, a, b)
    * paths(graph, b, "out")
    + paths(graph, "svr", b)
    * paths(graph, b, a)
    * paths(graph, a, "out")

  count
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

fn count_paths(
  graph: dict.Dict(String, List(String)),
  from: String,
  to: String,
  memo: dict.Dict(String, Int),
) -> #(Int, dict.Dict(String, Int)) {
  case from == to {
    True -> #(1, memo)
    False ->
      case dict.get(memo, from) {
        Ok(n) -> #(n, memo)
        Error(_) -> {
          let #(total, memo) =
            graph
            |> dict.get(from)
            |> result.unwrap([])
            |> list.fold(#(0, memo), fn(acc, next) {
              let #(sum, memo) = acc
              let #(n, memo) = count_paths(graph, next, to, memo)
              #(sum + n, memo)
            })
          #(total, dict.insert(memo, from, total))
        }
      }
  }
}

fn paths(graph, from: String, to: String) -> Int {
  let #(n, _) = count_paths(graph, from, to, dict.new())
  n
}
