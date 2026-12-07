library(purrr)

solve_day7_part2 <- function(input, target = "X") {
  instructions <- parse_instructions(input)

  loc_names <- unique(unlist(c(instructions$subject, instructions$objects)))
  types <- instructions$type

  # to pass the instructions a set of equations to R's qr.solve()
  # we need to arrange as: coefficients = constants
  # creating a matrix for each

  # from our 3 types of equations
  #   at: A = (x, y)
  #   from: A = B + (x, y)
  #   between: A = B + (C - B) / 2
  # our constants are (x, y), or (0, 0) for 'between'
  constants <- ifelse(
    types != "between",
    lapply(instructions$nums, \(num_list) unlist(num_list)),
    list(c(0, 0))
  )

  # all 3 types will have have coefficient 1 * A, I'll add that last
  # so first finding the other coefficients
  # for type of equation
  #   from: A - B = + (x, y)
  # in form:
  #   from: A - B = (x, y)
  # i.e., -1 * B

  coeffs <- ifelse(
    types == "from",
    lapply(instructions$objects, \(obj) setNames(-1, unlist(obj)[[1]])),
    list(numeric())
  )

  # in form coefficients = constants
  # between:
  #   A - (B + (C - B)) / 2 = 0
  #   A - 0.5 * B - 0.5 C = 0
  coeffs <- ifelse(
    types == "between",
    lapply(instructions$objects, \(obj) setNames(rep(-0.5, 2), unlist(obj))),
    coeffs
  )

  # Add in 1 * A
  coeffs <- map2(
    coeffs,
    instructions$subject,
    \(x, name) c(x, setNames(1, name))
  )

  # after pulling out all of the coefficients and constants
  # we need to put them in matrix form
  size = length(loc_names)

  const_matr <- matrix(unlist(constants), ncol = 2, byrow = TRUE)

  coeffs_matr <- matrix(
    0,
    nrow = length(types),
    ncol = length(loc_names),
    dimnames = list(NULL, loc_names)
  )

  for (i in seq_along(coeffs)) {
    coeffs_matr[i, names(coeffs[[i]])] <- coeffs[[i]]
  }

  # finally, the solver does the heavy lifting
  solutions <- qr.solve(coeffs_matr, const_matr)

  loc <- round(solutions[target, ])
  paste0(loc, collapse = ",")
}
