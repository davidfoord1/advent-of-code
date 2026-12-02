def solve_day2_part2(text):
    text = text[0].rstrip()

    unique = set(text)
    num_unique = len(unique)

    # solve distances for first occurence of sorted colours
    first = [''.join(colour for colour in 'rvbygo' if colour in unique)]
    steps = solve_day2_part1(first)

    # the distance for all other occurrences is the full number of colors (6)
    steps += (len(text) - num_unique) * 6

    return steps
