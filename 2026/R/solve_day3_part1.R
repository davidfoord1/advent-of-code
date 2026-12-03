solve_day3_part1 <- function(input) {
  map_info <- list(map = aoc_input_to_chr_matrix(input))

  map_info[["width"]] <- ncol(map_info[["map"]])
  map_info[["length"]] <- nrow(map_info[["map"]])

  tree_locs <- which(map_info[["map"]] == "#", arr.ind = TRUE)

  square_counts <- apply(
    tree_locs,
    MARGIN = 1,
    FUN = \(loc) count_tree_squares(map_info, loc),
    simplify = FALSE
  )

  sum(unlist(square_counts))
}

# from the top-left position of a potential square
# check for every possible square
count_tree_squares <- function(map_info, loc) {
  if (loc[["row"]] == map_info[["width"]] | loc[["col"]] == map_info[["length"]]) {
    return(0)
  }

  max_width <- map_info[["width"]] - loc[["row"]]
  max_length <- map_info[["length"]] - loc[["col"]]
  max_dist <- min(max_width, max_length)

  distances <- seq(1, max_dist)

  squares <- vapply(
    distances,
    \(dist) is_tree_square(map_info[["map"]], loc, dist),
    logical(1)
  )

  sum(squares)
}

# check for squares by
# checking for a tree at equal distance in each, and both, directions
is_tree_square <- function(map, loc, dist) {
  all(
    map[ loc[["row"]] + dist, loc[["col"]] ] == "#",
    map[ loc[["row"]], loc[["col"]] + dist ] == "#",
    map[ loc[["row"]] + dist, loc[["col"]] + dist ] == "#"
  )
}
