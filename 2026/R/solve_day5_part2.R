solve_day5_part2 <- function(input) {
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

  microwave_visited <<- numeric(9999L)
  unvisited <<- -1L
  microwave_visited[] <<- unvisited

  press_count <- 0L

  repeat {
    if (press_count == 0L) {
      current_states <- 0L
    } else {
      current_states <- which(microwave_visited == press_count)
    }

    if(length(current_states) == 0L) break

    for (button in buttons) {
      for (state in current_states) {
        press(button, state, press_count)
      }
    }

    press_count <- press_count + 1L
  }

  sum(which(microwave_visited >= 0L))
}

press <- function(button, display, count) {
  UseMethod("press")
}

press.multiply <- function(button, display, count) {
  num <- as.integer(display) * button

  num_is_valid <- num <= length(microwave_visited) && num > 0L

  if (num_is_valid && microwave_visited[num] == unvisited) {
    microwave_visited[num] <<- count + 1L
  }
}

press.append <- function(button, display, count) {
  if (display == "0") {
    num <- button
  } else {
    num <- as.integer(paste0(display, button))
  }

  num_is_valid <- num <= length(microwave_visited) && num > 0L

  if (num_is_valid && microwave_visited[num] == unvisited) {
    microwave_visited[num] <<- count + 1L
  }
}

press.octal <- function(button, display, count) {
  num <- as.integer(as.character(as.octmode(display)))

  num_is_valid <- num <= length(microwave_visited) && num > 0L

  if (num_is_valid && microwave_visited[num] == unvisited) {
    microwave_visited[num] <<- count + 1L
  }
}

press.delete <- function(button, display, count) {
  nchars <- nchar(display)

  if (nchars == 1L) return(NULL)

  num <- as.integer(substr(display, 1L, nchars - 1L))

  num_is_valid <- num <= length(microwave_visited) && num > 0L

  if (num_is_valid && microwave_visited[num] == unvisited) {
    microwave_visited[num] <<- count + 1L
  }
}

press.divide <- function(button, display, count) {
  num <- as.integer(display) %/% button

  num_is_valid <- num <= length(microwave_visited) && num > 0L

  if (num_is_valid && microwave_visited[num] == unvisited) {
    microwave_visited[num] <<- count + 1L
  }
}

press.replace <- function(button, display, count) {
  num <- gsub(button[["from"]], button[["to"]], display)
  num <- as.integer(num)

  if (num != display) {
    num_is_valid <- num <= length(microwave_visited) && num > 0L

    if (num_is_valid && microwave_visited[num] == unvisited) {
      microwave_visited[num] <<- count + 1L
    }
  }
}
