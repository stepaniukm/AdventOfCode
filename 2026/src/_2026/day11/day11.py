from collections import defaultdict
from itertools import pairwise

type Range = tuple[tuple[float, float], int]


def part1(input: list[str]) -> int:
    ACC = 2026

    for line in input:
        match line.split(" "):
            case ["acc", "=", num, "-", "acc", "if", "acc", ineq, number2]:
                s = int(num)
                if ineq == "<":
                    if ACC < int(number2):
                        ACC = s - ACC
                    else:
                        pass
                else:
                    if ACC > int(number2):
                        ACC = s - ACC
                    else:
                        pass
            case ["acc", "=", num, "-", "acc"]:
                s = int(num)
                ACC = s - ACC
            case ["acc", "=", "acc", "+", number, "if", "acc", ineq, number2]:
                s = int(number)
                if ineq == "<":
                    if ACC < int(number2):
                        ACC += s
                    else:
                        pass
                else:
                    if ACC > int(number2):
                        ACC += s
                    else:
                        pass
            case ["acc", "=", "acc", "+", number]:
                s = int(number)
                ACC += s

    return ACC


def part2(input: list[str]) -> int:
    ranges: list[Range] = [((-float("inf"), float("inf")), 1)]

    for line in input:
        match line.split(" "):
            case ["acc", "=", num, "-", "acc", "if", "acc", ineq, number2]:
                s = int(num)
                n2 = int(number2)
                new_ranges = []
                for r in ranges:
                    cut = n2 - 1 if ineq == "<" else n2
                    for part in split_range_on(r, cut):
                        lo = part[0][0]
                        holds = lo < n2 if ineq == "<" else lo > n2
                        new_ranges.append(reflect_range_and_add_s(part, s) if holds else part)
                ranges = combine_ranges(new_ranges)
            case ["acc", "=", num, "-", "acc"]:
                s = int(num)
                new_ranges = []
                for r in ranges:
                    new_ranges.append(reflect_range_and_add_s(r, s))
                ranges = new_ranges
            case ["acc", "=", "acc", "+", number, "if", "acc", ineq, number2]:
                s = int(number)
                n2 = int(number2)
                new_ranges = []
                for r in ranges:
                    cut = n2 - 1 if ineq == "<" else n2
                    for part in split_range_on(r, cut):
                        lo = part[0][0]
                        holds = lo < n2 if ineq == "<" else lo > n2
                        new_ranges.append(add_s_to_range(part, s) if holds else part)
                ranges = combine_ranges(new_ranges)
            case ["acc", "=", "acc", "+", number]:
                s = int(number)
                new_ranges = []
                for r in ranges:
                    new_ranges.append(add_s_to_range(r, s))
                ranges = new_ranges

    target = 2026
    for (min, max), k in ranges:
        if min <= target and max >= target:
            return k
    return 0


def add_s_to_range(range: Range, s: int) -> Range:
    (lo, hi), k = range
    return ((lo + s, hi + s), k)


def reflect_range_and_add_s(range: Range, s: int) -> Range:
    (lo, hi), k = range
    return ((s - hi, s - lo), k)


def simplify_ranges(ranges: list[Range]) -> list[Range]:
    if not ranges:
        return []
    result = []
    (cur_lo, cur_hi), cur_k = ranges[0]
    for (lo, hi), k in ranges[1:]:
        if k == cur_k and cur_hi + 1 == lo:
            cur_hi = hi
        else:
            result.append(((cur_lo, cur_hi), cur_k))
            cur_lo, cur_hi, cur_k = lo, hi, k
    result.append(((cur_lo, cur_hi), cur_k))
    return result


def split_range_on(r: Range, n: float) -> list[Range]:
    (lo, hi), k = r
    parts = [((lo, min(hi, n)), k), ((max(lo, n + 1), hi), k)]
    return [p for p in parts if p[0][0] <= p[0][1]]


def combine_ranges(*lists: list[Range]) -> list[Range]:
    events: dict[float, int] = defaultdict(int)
    for lst in lists:
        for (lo, hi), k in lst:
            events[lo] += k
            events[hi + 1] -= k

    result: list[Range] = []
    cur = 0
    for p, nxt in pairwise(sorted(events)):
        cur += events[p]
        if cur != 0:
            result.append(((p, nxt - 1), cur))
    return simplify_ranges(result)
