from math import sqrt

type Coords = tuple[int, int]
type Diff = tuple[int, int]
type Grid = dict[Coords, str]
type Neighbors = list[Diff]

EMPTY = "."
BLOCK = "#"


def part1(input: list[str]) -> int:
    g = parse_grid(input)
    solved = solve_grid(g)
    return sum_grid(solved)


def part2(input: list[str]) -> int:
    g = parse_grid(input)
    solved = solve_grid(g)
    groups = get_dots_groups(solved)

    return 0


def parse_grid(input: list[str]) -> Grid:
    g: Grid = {}
    for y, line in enumerate(input):
        for x, char in enumerate(line):
            g[(x, y)] = char
    return g


def get_neighbors(grid: Grid, position: Coords) -> Neighbors:
    neighbors: Neighbors = []
    for diff in [(-1, 0), (0, -1), (0, 1), (1, 0)]:
        n = (position[0] + diff[0], position[1] + diff[1])
        if n in grid and grid[n] != BLOCK:
            neighbors.append(diff)
    return neighbors


def get_neighbors_connecting(grid: Grid, position: Coords) -> Neighbors:
    neighbors = get_neighbors(grid, position)

    new_neighbors: Neighbors = []
    for diff in neighbors:
        n = (position[0] + diff[0], position[1] + diff[1])
        n_shape = grid[n]
        good_shapes = get_connecting_shapes_for_diff(diff)
        if n_shape in good_shapes:
            new_neighbors.append(diff)

    return new_neighbors


def get_connecting_shapes_for_diff(diff: Diff) -> list[str]:
    match diff:
        case (-1, 0):
            return ["F", "-", "L"]
        case (0, -1):
            return ["7", "|", "F"]
        case (0, 1):
            return ["L", "|", "J"]
        case (1, 0):
            return ["7", "-", "J"]
    return []


def get_shape_for_neighbors(neighbors: Neighbors) -> str:
    match neighbors:
        case ((-1, 0), (0, -1)) | ((0, -1), (-1, 0)):
            return "J"
        case ((1, 0), (0, -1)) | ((0, -1), (1, 0)):
            return "L"
        case ((-1, 0), (0, 1)) | ((0, 1), (-1, 0)):
            return "7"
        case ((1, 0), (0, 1)) | ((0, 1), (1, 0)):
            return "F"
        case ((-1, 0), (1, 0)) | ((1, 0), (-1, 0)):
            return "-"
        case ((0, -1), (0, 1)) | ((0, 1), (0, -1)):
            return "|"
        case _:
            raise ValueError(f"Nieprawidłowi sąsiedzi: {neighbors}")


def solve_grid(g: Grid) -> Grid:
    next_g = g.copy()

    changed = True
    while changed:
        changed = False
        for k, v in next_g.items():
            if v != EMPTY:
                continue

            connecting = get_neighbors_connecting(next_g, k)
            possible = [
                d
                for d in get_neighbors(next_g, k)
                if d in connecting or next_g[(k[0] + d[0], k[1] + d[1])] == EMPTY
            ]

            if len(connecting) == 2:
                next_shape = get_shape_for_neighbors(connecting)
                next_g[k] = next_shape
                changed = True
            elif len(possible) == 2:
                next_shape = get_shape_for_neighbors(possible)
                next_g[k] = next_shape
                changed = True

    return next_g


def print_grid(g: Grid) -> None:
    s = int(sqrt(len(g)))
    for y in range(s):
        for x in range(s):
            print(g.get((x, y), "."), end="")
        print()


def get_dots_groups(g: Grid) -> list[list[Coords]]:
    groups: list[list[Coords]] = []
    visited: set[Coords] = set()

    for start, v in g.items():
        if v != EMPTY or start in visited:
            continue

        visited.add(start)
        group = [start]
        for x, y in group:
            for dx, dy in [(-1, 0), (0, -1), (0, 1), (1, 0)]:
                n = (x + dx, y + dy)
                if g.get(n) == EMPTY and n not in visited:
                    visited.add(n)
                    group.append(n)

        groups.append(group)

    return groups


def sum_grid(g: Grid) -> int:
    sum = 0
    for pos, shape in g.items():
        factor = pos[1] + 1 + (pos[0]) * 1000
        match shape:
            case "|":
                sum += factor * 2
            case "-":
                sum += factor * 3
            case "L":
                sum += factor * 11
            case "J":
                sum += factor * 13
            case "7":
                sum += factor * 7
            case "F":
                sum += factor * 5

    return sum


def does_grid_make_one_loop(g: Grid) -> bool:
    expected_len = len(g) - len([k for k, v in g.items() if v == BLOCK])
    start = (0, 0)
    current = start
    visited: list[Coords] = [start]
    while len(visited) != expected_len:
        print(current)
        appended = False
        connected_neighbors = get_neighbors_connecting(g, current)
        for dx, dy in connected_neighbors:
            n = (current[0] + dx, current[1] + dy)
            if n not in visited:
                visited.append(n)
                current = n
                appended = True
                break
        if not appended:
            return False
    return True

def is_consistent(g: Grid, group: list[Coords]) -> bool:
    group_coords = set(group)
    directions = [(-1, 0), (1, 0), (0, -1), (0, 1)]

    for coord in group:
        shape = g.get(coord)
        if shape is None:
            return False

        if shape == EMPTY:
            connecting = get_neighbors_connecting(g, coord)
            possible = [
                diff
                for diff in get_neighbors(g, coord)
                if diff in connecting
                or g[(coord[0] + diff[0], coord[1] + diff[1])] == EMPTY
            ]

            if len(connecting) > 2 or len(possible) < 2:
                return False
            continue

        for dx, dy in directions:
            neighbor = (coord[0] + dx, coord[1] + dy)
            if neighbor not in group_coords or neighbor not in g:
                continue

            neighbor_shape = g[neighbor]
            if neighbor_shape in (EMPTY, BLOCK):
                continue

            current_connects = shape in get_connecting_shapes_for_diff((-dx, -dy))
            neighbor_connects = neighbor_shape in get_connecting_shapes_for_diff((dx, dy))
            if current_connects != neighbor_connects:
                return False

    return True
