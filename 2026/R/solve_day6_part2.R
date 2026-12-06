library(igraph)

solve_day6_part2 <- function(input) {
  anchor_coords <- matrix(
    # c(11, 20, 10, 22, 12, 20), sample
    c(47, 30, 29, 59, 56, 35),
    byrow = TRUE,
    ncol = 2
  )

  find_coordinates(input, anchor_coords, target_id = "2026")
}

find_coordinates <- function(input, anchor_coords, target_id) {
  manual <- read.table(text = input, sep="-")
  names(manual) <- c("lights", "connections")

  manual[["connections"]] <- strsplit(manual[["connections"]], ",")

  from_nodes <- rep(manual[["lights"]], lengths(manual[["connections"]]))
  to_nodes   <- unlist(manual[["connections"]])

  edges <- c(rbind(from_nodes, to_nodes))
  light_grid <- make_graph(unlist(edges), directed = FALSE)

  # use the anchor coords to find the length of a single edge to scale the graph
  anchor_names <- c("1", "2", "3")

  coord_dist <- as.numeric(dist(anchor_coords, method = "manhattan"))
  edge_count <- distances(light_grid, v = anchor_names, to = anchor_names)
  edge_count <- as.numeric(as.dist(edge_count))

  edge_length <- mean(coord_dist / edge_count)
  # it turns out this is 1, so no scaling was required...

  # Build the full lights grid from the graph
  # get all distances from 1 corner
  corner_vertices <- which(degree(light_grid) == 2L)
  corner_1 <- corner_vertices[1]
  distances_from_corner_1 <- as.numeric(distances(light_grid, v = corner_1))

  # distances from an adjacent corner
  other_corners <- corner_vertices[-1]
  corner_2 <- other_corners[which.min(distances_from_corner_1[other_corners])]
  distances_from_corner_2 <- as.numeric(distances(light_grid, v = corner_2))

  # square grid width between adjacent corners
  grid_width <- distances_from_corner_1[corner_2]

  # list all grid coords by combining the distances from the 2 corners
  coord_list <- data.frame(
    id = V(light_grid)$name,
    row = (distances_from_corner_1 + distances_from_corner_2 - grid_width) / 2L,
    col = (distances_from_corner_1 - distances_from_corner_2 + grid_width) / 2L
  )

  # scale by edge length
  coord_list$row = coord_list$row * edge_length
  coord_list$col = coord_list$col * edge_length

  # we don't know which corner is which on the oriented coordinates
  # so we will try all possible coordinates
  orientations <- list(
    data.frame(x =  coord_list$row, y =  coord_list$col, id = coord_list$id),
    data.frame(x =  coord_list$row, y = -coord_list$col, id = coord_list$id),
    data.frame(x = -coord_list$row, y =  coord_list$col, id = coord_list$id),
    data.frame(x = -coord_list$row, y = -coord_list$col, id = coord_list$id),
    data.frame(x =  coord_list$col, y =  coord_list$row, id = coord_list$id),
    data.frame(x =  coord_list$col, y = -coord_list$row, id = coord_list$id),
    data.frame(x = -coord_list$col, y =  coord_list$row, id = coord_list$id),
    data.frame(x = -coord_list$col, y = -coord_list$row, id = coord_list$id)
  )

  # checking each coordinate orientation
  # for whether the given coordinate points match
  for (candidate in orientations) {
    # we anchor the grid to the first given coordinate
    x_offset <- anchor_coords[1, 1] - candidate[candidate$id == "1", "x"]
    y_offset <- anchor_coords[1, 2] - candidate[candidate$id == "1", "y"]

    candidate$x <- candidate$x + x_offset
    candidate$y <- candidate$y + y_offset

    # then check that all anchor coordinates match
    anchor_rows <- match(anchor_names, candidate$id)

    anchors_match <- all(
      candidate[anchor_rows, "x"] == anchor_coords[, 1] &
      candidate[anchor_rows, "y"] == anchor_coords[, 2]
    )

    if (anchors_match) {
      aligned_grid <- candidate
      break
    }
  }

  # once we have the right alignment we just grab the coords by ID
  location <- aligned_grid[aligned_grid$id == target_id, ]
  paste0(location$x, ",", location$y)
}
