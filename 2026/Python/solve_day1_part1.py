from collections import Counter
from math import prod

def solve_day1_part1(text):
    counts = Counter(text).most_common(3)

    return prod(int(num) for num, count in counts)
