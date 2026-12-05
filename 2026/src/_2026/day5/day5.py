import re
import sys
from itertools import product
from typing import Literal, TypedDict

sys.setrecursionlimit(12500)


class Op(TypedDict):
    op: Literal["app", "mul", "div", "swap", "bksp", "oct"]
    arg: list[int]


def part1(input: list[str]) -> int:
    buttons = input[0].split(" ")
    buttons_parsed = [parse_button(button) for button in buttons]
    s = set()

    for buttons in product(buttons_parsed, repeat=3):
        current = 0
        for button in buttons:
            current = apply_button(current, button)
        s.add(current)

    return sum(s)


def part2(input: list[str]) -> int:
    buttons = input[0].split(" ")
    buttons_parsed = [parse_button(button) for button in buttons]
    s = set()

    for i in range(10000):
      res = search(0, i, buttons_parsed, set())
      if res: s.add(i)

    return sum(s)

def parse_button(button: str) -> Op:
    if re.match(r"^\[\d+\]$", button):
        return {"op": "app", "arg": [int(button[1:-1])]}
    elif re.match(r"^\[/\d+\]$", button):
        return {"op": "div", "arg": [int(button[2:-1])]}
    elif re.match(r"^\[\*\d+\]$", button):
        return {"op": "mul", "arg": [int(button[2:-1])]}
    elif re.match(r"^\[\d+->\d+\]$", button):
        args = list(map(int, button[1:-1].split("->")))
        return {"op": "swap", "arg": args}
    elif button == "[bksp]":
        return {"op": "bksp", "arg": []}
    elif button == "[oct]":
        return {"op": "oct", "arg": []}
    else:
        raise ValueError(f"Unknown button: {button}")

def apply_button(current: int, b: Op) -> int:
    if b["op"] == "app":
        return int(str(current) + str(b["arg"][0]))
    elif b["op"] == "mul":
        return current * b["arg"][0]
    elif b["op"] == "div":
        return current // b["arg"][0] if b["arg"][0] != 0 else current
    elif b["op"] == "swap":
        return int(str(current).replace(str(b["arg"][0]), str(b["arg"][1])))
    elif b["op"] == "bksp":
        return int(str(current)[:-1]) if current >= 10 else 0
    elif b["op"] == "oct":
        return int(oct(current)[2:])
    else:
        raise ValueError(f"Unknown operation: {b['op']}")

def apply_button_limited(current: int, b: Op) -> int:
    if b["op"] == "app":
        poss = int(str(current) + str(b["arg"][0]))
        return current if poss > 9999 else poss
    elif b["op"] == "mul":
        poss = current * b["arg"][0]
        return current if poss > 9999 else poss
    elif b["op"] == "div":
        return current // b["arg"][0] if b["arg"][0] != 0 else current
    elif b["op"] == "swap":
        poss = int(str(current).replace(str(b["arg"][0]), str(b["arg"][1])))
        return current if poss > 9999 else poss
    elif b["op"] == "bksp":
        return int(str(current)[:-1]) if current >= 10 else 0
    elif b["op"] == "oct":
        poss = int(oct(current)[2:])
        return current if poss > 9999 else poss
    else:
        raise ValueError(f"Unknown operation: {b['op']}")

def search(current: int, target: int, ops: list[Op], prev: set[int]):
  results = []
  for op in ops:
      value = apply_button_limited(current, op)
      prev.add(current)
      if (value == target): return True
      if (not value in prev):
        prev.add(value)
        res = search(value, target, ops, prev)
        results.append(res)

  return any(results)
