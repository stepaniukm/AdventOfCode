from pathlib import Path

from .day1.day1 import part1


def main() -> None:
    input_path = Path(__file__).parent / "day1" / "input.txt"
    with input_path.open() as input_file:
        input = parse_input(input_file.read())
    result = part1(input)
    print(f"Result: {result}")


def parse_input(input_data: str) -> list:
    return input_data.strip().splitlines()