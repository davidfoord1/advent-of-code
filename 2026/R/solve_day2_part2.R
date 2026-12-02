solve_day2_part2 <- function(input) {
  target_counts <- table(unlist(strsplit(input, "")))
  # start from r and reverse order for the rest
  # for maximum steps when changing colours
  target_order <- c("r", "v", "b", "g", "y", "o")
  target_counts <- target_counts[intersect(target_order, names(target_counts))]

  light_seq <- c("r", "o", "y", "g", "b", "v")
  len <- length(light_seq)
  pos <- 1L
  steps <- 0L

  for (target in names(target_counts)) {
    target_pos <- match(target, light_seq)

    # first of a colour (like part 1)
    if (target_pos > pos) {
      steps <- steps + target_pos - pos
    } else {
      steps <- steps + len - (pos - target_pos)
    }

    # step the full length for the rest of the occurrences of a colour
    steps <- steps + (target_counts[[target]] - 1) * len

    pos <- target_pos
  }

  steps
}
