library(igraph, warn.conflicts = FALSE)

solve_day6_part1 <- function(input) {
  manual <- read.table(text = input, sep="-")
  names(manual) <- c("lights", "connections")

  manual[["connections"]] <- strsplit(manual[["connections"]], ",")

  edges <- mapply(
    FUN <- \(x, y) lapply(y, \(val) c(x, val)),
    manual[["lights"]],
    manual[["connections"]]
  )

  edges <- unlist(edges)

  light_grid <- make_graph(edges)
  graph_center(light_grid)
}
