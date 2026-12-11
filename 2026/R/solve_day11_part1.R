solve_day11_part1 <- function(input, acc = 2026) {
  lines <- stringi::stri_split_fixed(input, " ")

  equations <- lapply(lines, \(line) line[3:5])
  equations <- vapply(equations, \(line) paste0(line, collapse = " "), character(1))

  conditions <- lapply(lines, \(line) if(length(line) > 5) line[8:9])

  conditions <- lapply(
    conditions,
    \(line) {
      if (!is.null(line)) {
        paste0('if (acc ', paste0(line, collapse = " "), ')')
      }
    }
  )

  codes <- vector("list", length(equations))

  for (i in seq_along(equations)) {
    if (is.null(conditions[[i]])) {
      codes[[i]] <- equations[[i]]
    } else {
      codes[[i]] <- paste(conditions[[i]], equations[[i]], 'else acc')
    }
  }

  for (code in codes) {
    acc <- eval(str2lang(code))
  }

  acc
}
