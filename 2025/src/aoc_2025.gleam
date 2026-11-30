import day11/day11
import gleam/int
import gleam/io
import helpers

pub fn main() -> Nil {
  let input = helpers.read_lines_from_file("./src/day11/simple-input.txt")
  let result = day11.part2(input)

  io.println("Result: " <> int.to_string(result))
}
