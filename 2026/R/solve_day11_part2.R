solve_day11_part2 <- function(input, target = 2026) {
  lines <- stringi::stri_split_fixed(input, " ")

  equations <- lapply(lines, \(line) line[3:5])
  conditions <- lapply(lines, \(line) if(length(line) > 5) line[7:9])

  current <- data.frame(low = target, high = target)

  for (i in seq(length(equations), 1)) {
    equation <- equations[[i]]
    add <- equation[[2L]] == "+"
    equation <- equation[-2]

    acc_pos <- which(equation == "acc")
    num <- as.numeric(equation[-acc_pos])

    # 3 forms of equation to deal with trying to find previous acc
    #   current value
    #   num from equation
    #   acc is value before equation
    if (add) {
      # if current = num + acc
      acc <- current - num
    } else {
      if (acc_pos == 1L) {
        # if current = acc - num
        acc <- current + num
      } else {
        #  if current = num - acc
        acc <- data.frame(
          low = num - current[["high"]],
          high = num - current[["low"]]
        )
      }
    }

    cond <- conditions[[i]]

    if (!is.null(cond)) {
      skipped <- current
      num <- as.numeric(cond[[3L]])

      if (cond[[2L]] == "<") {
        # keep values of calculated acc that satisfy the condition
        acc[["high"]] <- ifelse(
          acc[["high"]] < num,
          acc[["high"]],
          num - 1L
        )

        # keep current values that would skip the condition
        skipped[["low"]] <- ifelse(
          skipped[["low"]] > num,
          skipped[["low"]],
          num
        )
      } else {
        # acc > num
        # keep values of acc that satisfy the condition
        acc[["low"]] <- ifelse(
          acc[["low"]] > num,
          acc[["low"]],
          num + 1L
        )

        # keep current values that would skip the condition
        skipped[["high"]] <- ifelse(
          skipped[["high"]] < num,
          skipped[["high"]],
          num
        )
      }

      next_ranges <- rbind(acc, skipped)
    } else {
      # no condition
      next_ranges <- acc
    }

    # current <- sort(unique(unlist(next_ranges)))
    current <- prune_ranges(next_ranges)
  }

  sum(current$high - current$low + 1)
}

prune_ranges <- function(ranges) {
  ranges <- ranges[ranges$low <= ranges$high, ]

  # sort by low, tie break by high
  ranges <- sort_by(ranges, ~ list(low, high))

  # find max up to that point
  group_max <- cummax(ranges$high)

  # if the low value in the next row is less than the max + 1
  # we can combine them into 1 group
  group_max <- group_max[-length(group_max)] + 1
  ranges$group <- cumsum(c(1L, ranges$low[-1L] > group_max))

  # aggregate by the groups
  data.frame(
    low = aggregate(low ~ group, data = ranges, FUN = min)$low,
    high = aggregate(high ~ group, data = ranges, FUN = max)$high
  )
}
