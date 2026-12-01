solve_day1_part1 <- function(input) {
  input |>
    table() |>
    sort() |>
    names() |>
    tail(3) |>
    as.numeric() |>
    prod()
}
