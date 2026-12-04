solve_day4_part1 <- function(input) {
  barcodes <- lapply(input, \(str) unlist(strsplit(str, "")))

  # heuristics to cut down search through sequences
  illegible <- vapply(barcodes, \(code) sum(code == "?"), numeric(1))
  lengths <- vapply(barcodes, length, numeric(1))

  min_instrs <- ifelse(illegible >= lengths - 1L, 1L, NA)

  unique <- vapply(
    barcodes,
    \(code) length(unique(code[code != "?"])),
    numeric(1)
  )

  min_instrs <- ifelse(unique == 1L, 1L, min_instrs)
  min_instrs <- ifelse(is.na(min_instrs) & unique == lengths, unique, min_instrs)

  # actual searching of length
  for (i in seq_along(min_instrs)) {
    if (is.na(min_instrs[[i]])) {
      min_instrs[[i]] <- find_seq_len(barcodes[[i]])
    }
  }

  sum(min_instrs)
}

find_seq_len <- function(code) {
  target_len <- length(code)
  code_lengths <- seq(1L, target_len - 1L)

  for (len in code_lengths) {
    len_works <- TRUE

    for (seq_index in seq_len(len)) {
      if (seq_index == len) {
        code_indices <- seq_len(target_len) %% len  == 0L
      } else {
        code_indices <- seq_len(target_len) %% len  == seq_index
      }

      chars <- code[code_indices]
      chars <- chars[chars != "?"]

      if (length(chars) < 1L) next

      if (!all(chars == chars[[1]])) {
        len_works <- FALSE
        break
      }
    }

    if (len_works) {
      return(len)
    }
  }

  target_len
}
