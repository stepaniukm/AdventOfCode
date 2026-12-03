def part1(input: list[str]) -> int:
    s = len(input)
    m = get_map(input)
    squares = get_squares(m, s)

    return squares


def part2(input: list[str]) -> int:
    s = len(input)
    m = get_map(input)
    squares = get_squares_and_sqews(m, s)

    return squares


def get_map(input: list[str]) -> dict[tuple[int, int], bool]:
    map = {}
    for y, line in enumerate(input):
        for x, char in enumerate(line):
            if char == "#":
                map[(x, y)] = True
            else:
                map[(x, y)] = False
    return map


def get_squares(m: dict[tuple[int, int], bool], s: int) -> int:
    squares = 0

    for point in m:
        for d in range(1, s):
            if point[0] + d >= s:
                break
            if point[1] + d >= s:
                break

            top_left = point
            top_right = (point[0] + d, point[1])
            bottom_left = (point[0], point[1] + d)
            bottom_right = (point[0] + d, point[1] + d)

            if m[top_left] and m[top_right] and m[bottom_left] and m[bottom_right]:
                squares += 1

    return squares


def get_squares_and_sqews(m: dict[tuple[int, int], bool], s: int) -> int:
    squares = 0

    for x, y in m:
        for d in range(1, s):
            for db in range(d):
                da = d - db
                corners = [
                    (x, y),
                    (x + da, y + db),
                    (x + da - db, y + db + da),
                    (x - db, y + da),
                ]
                if all(0 <= cx < s and 0 <= cy < s for cx, cy in corners) and all(
                    m[c] for c in corners
                ):
                    squares += 1

    return squares
