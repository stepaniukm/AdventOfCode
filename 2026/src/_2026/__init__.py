from pathlib import Path

from .day3.day3 import part2


def main() -> None:
    input_path = Path(__file__).parent / "day3" / "input.txt"
    with input_path.open() as input_file:
        input = parse_input(input_file.read())
    result = part2(input)
    print(f"Result: {result}")


def parse_input(input_data: str) -> list:
    return input_data.strip().splitlines()