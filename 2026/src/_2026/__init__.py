from pathlib import Path

from .day9.day9 import part1, part2


def main() -> None:
    input_path = Path(__file__).parent / "day9" / "simple-input.txt"
    with input_path.open() as input_file:
        input = parse_input(input_file.read())
    result1 = part1(input)
    print(f"Result1: {result1}")
    result1 = part2(input)
    print(f"Result2: {result1}")


def parse_input(input_data: str) -> list:
    return input_data.strip().splitlines()