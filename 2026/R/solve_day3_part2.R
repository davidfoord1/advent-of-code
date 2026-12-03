solve_day3_part2 <- function(input) {
  grid <- aoc_input_to_chr_matrix(input)

  map_info <- list(
    is_tree = grid == "#",
    width = ncol(grid),
    length = nrow(grid)
  )

  tree_locs <- which(map_info[["is_tree"]], arr.ind = TRUE)

  rotated_squares <- apply(
    tree_locs,
    MARGIN = 1,
    FUN = \(loc) count_tree_squares_rotated(loc, map_info)
  )

  sum(rotated_squares)
}

count_tree_squares_rotated <- function(loc, map_info) {
  row <- loc[["row"]]
  col <- loc[["col"]]

  is_tree <- map_info[["is_tree"]]
  height <- map_info[["length"]]
  width <- map_info[["width"]]

  # we will travel along two directions from each corner
  # to each subsequent corner, dist_1 and dist_2
  max_dist_1 <- min(col - 1L, height - row - 1L)
  max_dist_2 <- min(width - col, height - row)

  if (max_dist_1 < 0L || max_dist_2 < 1L) {
    return(0L)
  }

  count <- 0L

  for (dist_1 in seq(0, max_dist_1)) {
    dist_2 <- seq_len(min(max_dist_2, height - row - dist_1))

    # traversing clockwise from the top(left) corner of the square
    # we find the valid dist_2s at the current dist_1
    # skipping to the next dist_1 if none remain

    # (top)right corner
    valid <- is_tree[row + dist_1, col + dist_2]
    dist_2 <- dist_2[valid]

    if (length(dist_2) == 0L) next

    # bottom(right) corner
    valid <- is_tree[cbind(
      row + dist_1 + dist_2,
      col + dist_2 - dist_1
    )]

    dist_2 <- dist_2[valid]

    if (length(dist_2) == 0L) next

    # (bottom)left corner
    valid <- is_tree[row + dist_2, col - dist_1]
    dist_2 <- dist_2[valid]

    count <- count + sum(valid)
  }

  count
}
