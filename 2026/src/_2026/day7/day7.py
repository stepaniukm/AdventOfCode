type Coords = tuple[int, int]
type Diff = tuple[int, int]
type LabelWithDiff = tuple[str, Diff]
type TwoLabels = tuple[str, str]
type Deps = dict[str, list[str]]
type Graph = dict[str, Coords | LabelWithDiff | TwoLabels]


def part1(input: list[str]) -> Coords:
    TARGET_LABEL = "SHOVEL"
    (g, deps) = parse_graph_and_deps(input, None)
    target_deps = get_deps_of_target(deps, TARGET_LABEL)
    clean_g = clean_graph(g, target_deps + [TARGET_LABEL])

    ret = solve_for_target(clean_g, TARGET_LABEL)
    return ret if isinstance(ret, tuple) else (0, 0)


def part2(input: list[str]) -> Coords:
    TARGET_LABEL = "X"
    (g, _) = parse_graph_and_deps(input, TARGET_LABEL)
    # target_deps = get_deps_of_target(deps, TARGET_LABEL)
    # clean_g = clean_graph(g, target_deps + [TARGET_LABEL])

    ret = solve_for_target(g, TARGET_LABEL)
    initially_solved = ret if isinstance(ret, dict) else {}

    return (0,0)


def get_deps_of_target(deps: Deps, target: str) -> list[str]:
    visited: set[str] = set()
    next = [d for d in deps[target] if not d in visited]
    l = len(next)

    while l > 0:
        next_next: set[str] = set()
        for n in next:
            visited.add(n)
            next_next = next_next.union({nn for nn in deps[n] if nn not in visited})
        next = list(next_next)
        l = len(next)

    return list(visited)


def clean_graph(g: Graph, allowed_keys: list[str]) -> Graph:
    new_g: Graph = {}
    for k, v in g.items():
        if k in allowed_keys:
            new_g[k] = v
    return new_g


def parse_graph_and_deps(input: list[str], target: str | None) -> tuple[Graph, Deps]:
    g: Graph = {}
    deps: Deps = {}

    for line in input:
        match line.split():
            case [label, "is", "at", coords]:
                [x_raw, y_raw] = coords.split(",")
                g[label] = (int(x_raw), int(y_raw))
                deps[label] = []
            case [label, "is", diff, "from", label2]:
                [x_diff, y_diff] = diff.split(",")
                diff = (int(x_diff), int(y_diff))
                if label2 == target:
                    g[label2] = (label, (-diff[0], -diff[1]))
                    deps[label2] = [label]
                g[label] = (label2, diff)
                deps[label] = [label2]
            case [label, "is", "between", label2, "and", label3]:
                g[label] = (label2, label3)
                deps[label] = [label2, label3]

    return (g, deps)


def as_coords(g: Graph, label: str) -> Coords | None:
    match g.get(label):
        case (int() as x, int() as y):
            return (x, y)
        case _:
            return None


def solve_for_target(g: Graph, target: str) -> Coords | Graph:
    current_g = dict(g)

    while (result := as_coords(current_g, target)) is None:
        changed = False
        for k, v in current_g.items():
            match v:
                case (str() as a, str() as b):
                    ref_a, ref_b = as_coords(current_g, a), as_coords(current_g, b)
                    if ref_a and ref_b:
                        (ax, ay), (bx, by) = ref_a, ref_b
                        current_g[k] = ((ax + bx) // 2, (ay + by) // 2)
                        changed = True
                case (str() as a, (int() as dx, int() as dy)):
                    if ref_a := as_coords(current_g, a):
                        ax, ay = ref_a
                        current_g[k] = (ax + dx, ay + dy)
                        changed = True
                case _:
                    pass
        if not changed:
            return current_g

    return result
