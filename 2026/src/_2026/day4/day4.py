from collections import Counter


def part1(input: list[str]) -> int:
    sum = 0
    for line in input:
        shortest = shortest_repeating_substring_len(line)
        sum += shortest

    return sum


def part2(input: list[str]) -> int:
    combined_input = "".join(input)
    return shortest_repeating_substring_len(combined_input)


def shortest_repeating_substring_len(s: str) -> int:
    c = Counter(s)
    if all(c == "?" for c in s) or (len(c) == 2 and "?" in c):
        return 1
    l = len(s)
    for i in range(1, l + 1):
        substring = s[:i]
        j = 0
        k = 0
        all_match = True
        choices = {}
        while j < l:
            ll = s[j]
            cl = substring[k]

            if cl != ll and cl != "?" and ll != "?":
                all_match = False
                break

            if cl == "?" and ll != "?":
                if k not in choices:
                    choices[k] = ll
                elif choices[k] != ll:
                    all_match = False
                    break
            j += 1
            k = (k + 1) % i
        if all_match:
          return i
    return 0
