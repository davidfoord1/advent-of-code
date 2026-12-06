def solve_day3_part2(text):
    grid = [line.rstrip() for line in text]
    return count_tree_squares(grid, use_rotation = True)
