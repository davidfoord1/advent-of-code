def solve_day3_part1(text):
    grid = [line.rstrip() for line in text]
    return count_tree_squares(grid, use_rotation = False)

def count_tree_squares(grid, use_rotation):
    count = 0

    map_info = {
        'grid': grid,
        'height': len(grid),
        'width': len(grid[0])
    }

    for row in range(map_info['height']):
        for col in range(map_info['width']):
            if grid[row][col] == '#':
                count += find_tree_squares(row, col, map_info, use_rotation)

    return count


def find_tree_squares(row, col, map_info, use_rotation):
    height = map_info['height']
    width = map_info['width']
    grid = map_info['grid']

    # treating the given row, col as the top(left) corner of the square we will
    # search in expanding distance to the bottom-right until we find another
    # tree

    # when we do, we construct the corners that follow in a clockwise fashion
    # and check for trees, using the distance we found

    # distance will actual be set with two distances for the 2 dimensions of the
    # grid

    # find the largest the distances can be based on the grid bounds

    # starting with dist_1 going south / down
    # if no rotation is allowed, dist_1 can only be 0

    if use_rotation:
        max_dist_1 = min(col, height - row - 1)
    else:
        max_dist_1 = 0

    max_dist_2 = min(width - col - 1, height - row - 1)

    # Exit early if no possible squares in bounds
    if max_dist_1 < 0 or max_dist_2 < 1:
        return 0

    count = 0

    for dist_1 in range(max_dist_1 + 1):
        max_dist_2_for_dist_1 = min(max_dist_2, height - row - dist_1 - 1)
        for dist_2 in range(1, max_dist_2_for_dist_1 + 1):
            # Second corner
            if grid[row + dist_1][col + dist_2] != '#':
                continue

            # Third corner
            if grid[row + dist_2][col - dist_1] != '#':
                continue

            # Fourth corner
            if grid[row + dist_1 + dist_2][col + dist_2 - dist_1] != '#':
                continue

            count += 1

    return count
