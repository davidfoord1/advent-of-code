solve_day8_part2 <- function(input) {
  seed <- stri_extract_all_regex(input[[1]], "\\s+([^\\s]+)")
  seed <- trimws(seed)

  pass_start <- as.integer(stri_extract_first_regex(input[[2]], "\\d+"))
  pass_length <- as.integer(stri_extract_first_regex(input[[3]], "\\d+"))

  pass_start <- 100000000000000 + pass_start
  seed_len <- nchar(seed)
  # to avoid generating an impossibly large string with part 1 approach
  # we need to work backwards from the password string position
  n_steps <- find_step_n(pass_start, seed_len)

  seed_i <- vapply(
    pass_start + 1L:pass_length - 1L,
    \(pos) find_seed_pos(pos, seed_len),
    numeric(1)
  )

  seed_chars <- unlist(strsplit(seed, ""))
  password <- paste0(seed_chars[seed_i], collapse = "")

  password
}


# trying to get a mathematical representation
# for step with seed length 5
# start: 6    7    9    12    16
# diff      1    2    3     4

# subtring stop:   seed_len + cumsum(n)
# triangle formula  = seed_len + n(n+1) / 2
#                   =  seed_len + (n^2 + n) / 2

# find minimum n to start a substring whose end is greater than
# the password start or target position
# rearrange for quadratic formula to a(n^2) + b(n) + c = 0

# pass_start > seed_len + (n^2 + n) / 2
# 2 * pass_start > 2 * seed_len + n^2 + n
# 0 > n^2 + n - 2 * pass_start + 2 * seed_len

# solve for n with form -b +- (sqrt(-b^2 - 4ac))/2a
# we only care about positive
find_step_n <- function(pos, seed_len) {
  ceiling((-1 + sqrt(1 + 8 * (pos - seed_len))) / 2)
}

# str: a b c d e a c b e d c c a e d
# str pos:       6 7 8 9 ...
# substr n:      1 2 2 3 3 3 4 4 4 4
# seed i:        1 3 2 6 5 3 3 1 5 4  -- will approach this in reverse
# ext substr i:  1 1 2 1 2 3 1 2 3 4
# full str i:    1 3 2 5 4 3 7 6 5 4  -- Resolve with 2n - i!
# 2n:            2 4 4 6 6 6 8 8 8 8
#
# 1. find the step number n of a full string position with the quadratic formula
# 2. find the full string position where substring n steps
# 3. find the index i of the current position within the substring
# 4. find the reference full string position as 2n - i
# 5. repeat until position is within seed
find_seed_pos <- function(pos, seed_len) {
  while (pos > seed_len) {
    n <- find_step_n(pos, seed_len)
    substr_start <- seed_len + tri_num(n - 1L) +1L
    substr_i <- pos - substr_start + 1L

    # reference index = 2n - i
    pos <- 2 * n - substr_i
  }

  pos
}

tri_num <- \(x) x*(x+1)/2
