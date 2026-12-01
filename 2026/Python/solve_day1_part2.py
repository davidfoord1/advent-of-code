from collections import Counter
from math import prod

def solve_day1_part2(text):
    counts = Counter(text).most_common()[:-4:-1]

    return prod(int(num) for num, count in counts)
