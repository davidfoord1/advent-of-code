solve_day2_part1 <- function(input) {
  targets <- unlist(strsplit(input, ""))

  light_seq <- c("r", "o", "y", "g", "b", "v")
  len <- length(light_seq)
  pos <- 1L
  steps <- 0L

  for (target in targets) {
    target_pos <- match(target, light_seq)

    if (target_pos > pos) {
      steps <- steps + target_pos - pos
    } else {
      steps <- steps + len - (pos - target_pos)
    }

    pos <- target_pos
  }

  steps
}
