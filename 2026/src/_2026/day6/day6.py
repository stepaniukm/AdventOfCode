import heapq
from itertools import repeat

type Point = tuple[int, int]
type Grid = list[list[str]]
type Graph = dict[str, set[str]]

def part1(input: list[str]) -> int:
  g = parse_graph(input)

  corners: set[str] = set()
  for (k, v) in g.items():
    if len(v) == 2: corners.add(k)

  return int(search(g, corners))


def part2(input: list[str]) -> Point:
    g = parse_graph(input)
    corners = {k for k, v in g.items() if len(v) == 2}
    grid = graph_to_grid(g, corners)

    t1, t2, t3 = (47, 30), (29, 59), (56, 35)
    expected = (sub(t1, t2), sub(t1, t3))

    for gr in orientations(grid):
        p1, p2, p3 = (find(gr, c) for c in "123")
        if (sub(p1, p2), sub(p1, p3)) == expected:
            return add(t1, sub(find(gr, "2026"), p1))
    return (-1, -1)

def search(g: Graph, starts: set[str]) -> str:
  currents: list[set[str]] = [{x} for x in starts]
  visited: list[set[str]] = list(repeat(set(), len(starts)))

  result = check_currents(currents)

  while not result:
    for (i, current) in enumerate(currents):
      next: set[str] = set()
      for item in current:
        next = next.union(g[item] - (visited[i] if i in visited else set()))
        visited[i].add(item)
      currents[i] = next

    result = check_currents(currents)

  return result

def find(grid: Grid, target: str) -> Point:
  for (y, row) in enumerate(grid):
    for (x, element) in enumerate(row):
      if element == target: return (x, y)
  return (-1, -1)

def check_currents(currents: list[set[str]])-> str | None:
  [checking, *rest] = currents

  for item in checking:
    if all(item in r for r in rest):
      return item
  return None


def parse_graph(input: list[str]) -> Graph:
  g: Graph = {}
  for line in input:
    parts = line.split("-")
    source = parts[0]
    targets = parts[1].split(",")

    for target in targets:
      s1 = g.get(source, set())
      s2 = g.get(target, set())

      s1.add(target)
      s2.add(source)

      g[source] = s1
      g[target] = s2

  return g

def graph_to_grid(input: Graph, corners: set[str]) -> Grid:
  [first_corner, *rest] = corners
  [first_of_rest, *restest] = rest
  distances = dijkstra(input, first_corner)

  smallest: str = first_of_rest;
  smallest_dist = distances[first_of_rest][0]
  for r in restest:
    [d, _] = distances[r]
    if d < smallest_dist:
      smallest = r
      smallest_dist = d

  [_, smallest_path] = distances[smallest]
  visited: set[str] = set()
  for p in smallest_path:
    visited.add(p)

  grid_len = len(smallest_path)
  grid: Grid = [[""] * grid_len for _ in range(grid_len - 1)]
  grid.insert(0, smallest_path)

  for y in range(1, grid_len):
    for x in range(grid_len):
      one_higher = grid[y-1][x]
      not_visited_higher_neighbors = [n for n in input[one_higher] if not n in visited]
      chosen = ''
      for neigh in not_visited_higher_neighbors:
         if not neigh in visited:
           chosen = neigh

      grid[y][x] = chosen
      visited.add(chosen)

  return grid

def rotate90(input: Grid)->Grid:
  return [list(row) for row in zip(*input[::-1])]
def flip(input: Grid)->Grid:
  return [list(reversed(row)) for row in input]

def dijkstra(g: Graph, start: str) -> dict[str, tuple[int, list[str]]]:
    dist = {start: 0}
    prev: dict[str, str] = {}
    pq = [(0, start)]
    while pq:
        d, u = heapq.heappop(pq)
        if d > dist[u]:
            continue
        for v in g.get(u, ()):
            nd = d + 1
            if nd < dist.get(v, float("inf")):
                dist[v] = nd
                prev[v] = u
                heapq.heappush(pq, (nd, v))

    def path(t: str) -> list[str]:
        p = [t]
        while p[-1] != start:
            p.append(prev[p[-1]])
        return p[::-1]

    return {t: (d, path(t)) for t, d in dist.items()}

def sub(a: Point, b: Point) -> Point:
    return (a[0] - b[0], a[1] - b[1])

def add(a: Point, b: Point) -> Point:
    return (a[0] + b[0], a[1] + b[1])

def orientations(grid: Grid):
    for _ in range(4):
        yield grid
        yield flip(grid)
        grid = rotate90(grid)