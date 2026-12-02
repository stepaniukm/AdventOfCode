from functools import cmp_to_key

order = ["r", "o", "y", "g", "b", "v"]
order_len = len(order)
START = "r"

def part1(input: list[str]) -> int:
    path = input[0]
    sum = 0
    index = order.index(START)

    for l in path:
      l_index = order.index(l)
      d = distance(l_index, index)
      sum += d
      index = l_index

    return sum


def part2(input: list[str]) -> int:
    path = input[0]
    path_sorted = "".join(sorted(path, key=cmp_to_key(compare)))

    return part1([path_sorted])

def compare(a: str, b:str):
  if (a == "r"): return -1
  if (b == "r"): return 1
  a_index = order.index(a)
  b_index = order.index(b)
  return b_index-a_index

def distance(l:int, r:int):
  if (l <= r):
    next = order_len - (r + 1)
    prev = l
    return next + prev + 1
  else:
    return l - r