from math import ceil, sqrt


def part1(input: list[str]) -> str:
  seed = input[0].split(" ")[1]
  start = int(input[1].split(" ")[2])
  length = int(input[2].split(" ")[2])

  target_length = start + length
  current = seed
  i = 0

  while len(current) < target_length:
    part = current[i:2*i+1]
    current += "".join(list(reversed(part)))
    i+=1

  return current[start-1:start+length-1]


def part2(input: list[str]) -> str:
  seed = input[0].split(" ")[1]
  start = int(input[1].split(" ")[2])+ 10 ** 14
  length = int(input[2].split(" ")[2])

  seed_len = len(seed)

  st: str = ""

  for i in range(length):
    p = start + i

    while p>seed_len:
      (s, ix) = get_step_and_index_for_position(p, seed_len)
      p = s + ix
    st += seed[p-1]

  return st

def get_step_and_index_for_position(position: int, seed_leng: int):
  step = ceil((-1 + sqrt(1 + 8 * (position - seed_leng))) / 2)
  raw_index = position - (seed_leng + (step - 1) * step // 2)
  index = step - raw_index

  return (step, index)

