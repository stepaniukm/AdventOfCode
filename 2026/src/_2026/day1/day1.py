from functools import reduce


def part1(input: list[str]) -> int:
    nums = [int(num) for num in input]
    frequs: dict[int, int] = {}

    for num in nums:
        frequs[num] = frequs.get(num, 0) + 1

    top_3 = sorted(frequs.items(), reverse=True, key=lambda item: item[1])[:3]
    multiplied = reduce(lambda x, y: x * y, [item[0] for item in top_3])

    return multiplied


def part2(input: list[str]) -> int:
    nums = [int(num) for num in input]
    frequs: dict[int, int] = {}

    for num in nums:
        frequs[num] = frequs.get(num, 0) + 1

    bottom_3 = sorted(frequs.items(), key=lambda item: item[1])[:3]
    multiplied = reduce(lambda x, y: x * y, [item[0] for item in bottom_3])

    return multiplied
