library(stringi)

solve_day8_part1 <- function(input) {
  seed <- stri_extract_all_regex(input[[1]], "\\s+([^\\s]+)")
  seed <- trimws(seed)

  start <- as.integer(stri_extract_first_regex(input[[2]], "\\d+"))
  nchars <- as.integer(stri_extract_first_regex(input[[3]], "\\d+"))
  target_len <- start + nchars - 1L

  i <-  0L
  password <- seed

  while(nchar(password) < target_len) {
    i <- i + 1L
    str_ext <- substr(password, i, i + i -1L)
    str_ext <- stri_reverse(str_ext)

    password <- paste0(password, str_ext)
  }

  substr(password, start, target_len)
}
