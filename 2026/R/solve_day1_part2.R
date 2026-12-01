solve_day1_part2 <- function(input) {
  input |>
    table() |>
    sort() |>
    names() |>
    head(3) |>
    as.numeric() |>
    prod()
}
