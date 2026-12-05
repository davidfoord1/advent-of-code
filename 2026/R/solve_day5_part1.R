solve_day5_part1 <- function(input) {
  solve_day5(max_presses = 3L, max_num = 999L)
}

solve_day5 <- function(max_presses = NULL, max_num = 999L) {
  buttons <- list(
    structure(6L, class = "multiply"),
    structure(4L, class = "append"),
    structure("oct", class = "octal"),
    structure(7L, class = "append"),
    structure("bksp", class = "delete"),
    structure(9L, class = "multiply"),
    structure(c(from = 1L, to = 9L), class = "replace"),
    structure(2L, class = "divide"),
    structure(c(from = 0L, to = 9L), class = "replace")
  )

  visited <- logical(max_num)
  queue <- 0L
  press_count <- 0L

  while (length(queue) > 0L) {
    if (!is.null(max_presses) && press_count >= max_presses) {
      break
    }

    next_states <- lapply(buttons, \(button) press(button, display = queue))

    next_states <- unique(unlist(next_states))

    next_states <- next_states[
      next_states > 0L & next_states <= max_num
    ]

    queue <- next_states[!visited[next_states]]
    visited[queue] <- TRUE

    press_count <- press_count + 1L
  }

  sum(which(visited))
}

press <- function(button, display) {
  UseMethod("press")
}

press.multiply <- function(button, display) {
  display * as.integer(button)
}

press.append <- function(button, display) {
  as.integer(paste0(display, button))
}

press.octal <- function(button, display) {
  as.integer(as.character(as.octmode(display)))
}

press.delete <- function(button, display) {
  display %/% 10L
}

press.divide <- function(button, display) {
  display %/% as.integer(button)
}

press.replace <- function(button, display) {
  as.integer(gsub(button[["from"]], button[["to"]], display))
}
