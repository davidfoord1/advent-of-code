solve_day3_part2 <- function(input) {
  map_info <- list(map = aoc_input_to_chr_matrix(input))

  map_info[["width"]] <- ncol(map_info[["map"]])
  map_info[["length"]] <- nrow(map_info[["map"]])

  tree_locs <- which(map_info[["map"]] == "#", arr.ind = TRUE)

  # use part 1 solution
  square_counts <- apply(
    tree_locs,
    MARGIN = 1,
    FUN = \(loc) count_tree_squares(map_info, loc),
    simplify = FALSE
  )

  rotated_squares <- apply(
    tree_locs,
    MARGIN = 1,
    FUN = \(loc) count_tree_squares_rotated(loc, map_info, tree_locs),
    simplify = FALSE
  )

  sum(unlist(square_counts), unlist(rotated_squares))
}

# from the top position of a potential rotated square
# check for every possible square
count_tree_squares_rotated <- function(loc, map_info, tree_locs) {
  if (loc[["col"]] == 1L
        || loc[["row"]] == map_info[["length"]]
        || loc[["col"]] == map_info[["width"]]) {
    return(0)
  }

  max_dist <- map_info[["length"]] - loc[["row"]]

  if (max_dist < 2) {
    return (0)
  }

  # manhattan distances
  total_distances <- seq(2, max_dist)

  dist_1 <- lapply(
    total_distances,
    \(dist) seq(1, dist - 1)
  )

  dist_2 <- Map(
    \(total, col) total - col,
    total_distances,
    dist_1
  )

  distances <- cbind(
    unlist(dist_1),
    unlist(dist_2)
  )

  squares <- apply(
    distances,
    MARGIN = 1,
    \(dist) is_tree_square_rotated(map_info, loc, dist, tree_locs)
  )

  sum(squares)
}

# check for squares by
# checking for a tree at equal distance in each, and both, directions
is_tree_square_rotated <- function(map_info, loc, dist, tree_locs) {
  loc2 <- loc3 <- loc + dist

  loc3[1] <- loc3[1] + dist[2]
  loc3[2] <- loc3[2] - dist[1]

  loc4 <- loc3 - dist

  locs <- rbind(loc2, loc3, loc4)

  locs_are_trees <- apply(
    locs,
    MARGIN = 1,
    function(x) {
      any(tree_locs[, "row"] == x["row"] &
          tree_locs[, "col"] == x["col"])
    }
  )

  all(locs_are_trees)
}
