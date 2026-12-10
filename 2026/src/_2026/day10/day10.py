
import heapq
from collections import deque

type Coords = tuple[int, int]
type Diff = tuple[int, int]
type Grid = dict[Coords, str]
type Neighbors = list[Diff]

type State = tuple[Coords, ...]
type Dist = dict[Coords, int]
DIRS: list[Diff] = [(-1, 0), (1, 0), (0, -1), (0, 1)]

EMPTY = "."
BLOCK = "#"
ROBOT = "@"
SHELTER = "S"


def part1(input: list[str]) -> int:
    boards = parse_boards(input)
    product = 1
    for board in boards:
        result = solve_board(board)
        product *= result

    return product


def part2(input: list[str]) -> int:
    boards = parse_boards(input)
    product = 1
    for board in boards:
        result = solve_board2(board)
        product *= result

    return product


def parse_boards(input: list[str]) -> list[tuple[Grid, tuple[int, int]]]:
    buffer: list[str] = []
    boards: list[tuple[Grid, tuple[int, int]]] = []
    for line in input:
        if line.strip():
            buffer.append(line)
        else:
            boards.append((parse_grid(buffer), (len(buffer[0]), len(buffer))))
            buffer = []
    if buffer:
        boards.append((parse_grid(buffer), (len(buffer[0]), len(buffer))))
    return boards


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
        if n in grid and grid[n] != BLOCK and grid[n] != ROBOT:
            neighbors.append(diff)
    return neighbors


def print_grid(g: tuple[Grid, tuple[int, int]]) -> None:
    for y in range(g[1][1]):
        for x in range(g[1][0]):
            print(g[0].get((x, y), "."), end="")
        print()


def solve_board(board: tuple[Grid, tuple[int, int]]) -> int:
    grid, _ = board
    starts: list[Coords] = []
    ends: list[Coords] = []
    for k, v in grid.items():
        if v == ROBOT:
            starts.append(k)
        if v == SHELTER:
            ends.append(k)
    starts_sorted_from_left = sorted(starts, key=lambda x: x[0])
    ends_sorted_from_left = sorted(ends, key=lambda x: x[0])

    pairs = list(zip(starts_sorted_from_left, ends_sorted_from_left))
    sum = 0
    for start, end in pairs:
        result = solve_board_part(grid, start, end, set())
        sum += result
    return sum


def solve_board_part(
    grid: Grid, current: Coords, end: Coords, visited: set[Coords]
) -> int:
    if current == end:
        return len(visited)
    neighbors = get_neighbors(grid, current)
    results = []
    for neighbor in neighbors:
        n = (current[0] + neighbor[0], current[1] + neighbor[1])
        if n not in visited:
            r = solve_board_part(grid, n, end, visited | {current})
            results.append(r)

    positive = [r for r in results if r > 0]
    return min(positive) if positive else 0


def solve_board2(board: tuple[Grid, tuple[int, int]]) -> int:
    grid, _ = board
    starts: list[Coords] = []
    ends: list[Coords] = []
    for k, v in grid.items():
        if v == ROBOT:
            starts.append(k)
        if v == SHELTER:
            ends.append(k)
    starts_sorted_from_left = sorted(starts, key=lambda x: x[0])
    ends_sorted_from_left = sorted(ends, key=lambda x: x[0])

    return shortest(grid, starts_sorted_from_left, ends_sorted_from_left)

def step(grid: Grid, pos: Coords, diff: Diff) -> Coords:
    next = (pos[0] + diff[0], pos[1] + diff[1])
    next_shape = grid[next]
    return next if next_shape != BLOCK else pos

def dist_from(grid: Grid, end: Coords) -> Dist:
    d: Dist = {end: 0}
    q: deque[Coords] = deque([end])
    while q:
        p = q.popleft()
        for move in DIRS:
            n = step(grid, p, move)
            if n not in d:
                d[n] = d[p] + 1
                q.append(n)
    return d

def shortest(grid: Grid, starts: list[Coords], ends: list[Coords]) -> int:
    d: Dist = {}
    for end in ends:
        d |= dist_from(grid, end)
    return astar(grid, d, tuple(starts), tuple(ends))


def astar(grid: Grid, d: Dist, s0: State, goal: State) -> int:
    def h(s: State) -> int:
      return max(d[p] for p in s)

    best_g: dict[State, int] = {s0: 0}
    heap: list[tuple[int, int, State]] = [(h(s0), 0, s0)]

    while heap:
        _, g, s = heapq.heappop(heap)
        current_best = best_g.get(s, None)
        if current_best is not None and current_best < g:
            continue
        if s == goal:
            return g
        for move in DIRS:
            t: State = tuple(step(grid, p, move) for p in s)
            ng = g + 1
            current_best_t = current_best = best_g.get(t, float('inf'))
            if ng < current_best_t:
                best_g[t] = ng
                heapq.heappush(heap, (ng + h(t), ng, t))
    return -1