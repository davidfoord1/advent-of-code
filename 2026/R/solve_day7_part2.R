solve_day7_part1 <- function(input) {
  instructions <- parse_instructions(input)

  loc <- find_location("SHOVEL", instructions)

  paste0(loc, collapse = ",")
}

parse_instructions <- function(input) {
  locations <- stringi::stri_extract_all_regex(input, "[A-Z]+")
  types <- stringi::stri_extract_first_regex(input, "at|from|between")

  nums <- stringi::stri_extract_all_regex(input, "[+-]?\\d+")
  nums <- lapply(nums, as.integer)

  subjects <- lapply(locations, \(loc) loc[[1]])

  objects <- ifelse(
    types == "between",
    lapply(locations,  \(loc) loc[c(2, 3)]),
    NA
  )

  objects <- ifelse(
    types == "from",
    lapply(locations,  \(loc) loc[2]),
    objects
  )

  tibble::tibble(
    subject = subjects,
    type = types,
    nums = nums,
    objects = objects
  )
}

find_location <- function(subject, instructions) {
  instruction <- instructions[instructions[["subject"]] == subject, ]

  type <- instruction[["type"]]
  nums <- unlist(instruction[["nums"]])
  object <- unlist(instruction[["objects"]])

  if (type == "at") {
    return(nums)
  }

  if (type == "from") {
    object_loc <- find_location(object, instructions)

    return(object_loc + nums)
  }

  # (type == "between")
  first_loc <- find_location(object[[1]], instructions)
  second_loc <- find_location(object[[2]], instructions)

  dist <- second_loc - first_loc

  return(first_loc + dist / 2)
}
