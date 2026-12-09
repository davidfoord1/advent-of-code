library(purrr)

solve_day9_part1 <- function(input) {
  main_board <- aoc_input_to_chr_matrix(input)
  width <- ncol(main_board)
  height <- nrow(main_board)

  # surround by obstruction for edge check
  check_board <- grow_matrix(main_board, border = "#", width, height)

  # check in offset direction for connecting tile
  check_info <- list(
    u = list(tiles = c("F", "7", "|"), col_offset = 0L, row_offset = -1L),
    d = list(tiles = c("J", "L", "|"), col_offset = 0L, row_offset = +1L),
    l = list(tiles = c("F", "L", "-"), col_offset = -1L, row_offset = 0L),
    r = list(tiles = c("J", "7", "-"), col_offset = +1L, row_offset = 0L)
  )

  types <- c('#', 'F', '7', 'L', 'J', '|', '-', '.')
  prev_check <- ""

  repeat {
    conns <- lapply(types, \(type) check_board == type)
    names(conns) <- types

    curr_check <- which(conns[["."]])

    # stop when no more can be identified
    if (identical(curr_check, prev_check)) break

    dir_conns <- lapply(
      check_info,
      \(info) check_dir_for_conn(info, conns, width, height)
    )

    # now we have whether a tile can connect in each direction, we can start
    # applying some logic for what shape could go there

    # we can know the shape for any tile with two connecting tiles,
    # because there are no T junctions

    # if a tile has  two non-connecting directions
    # it must connect to the other two
    available_conns <- reduce2(
      dir_conns,
      names(dir_conns),
      \(a, b, s) paste0(a, ifelse(is.na(b) | b, matrix(s, width, height), "")),
      .init = ""
    )

    a_tiles <- get_trace(available_conns)

    # and if we know two connecting directions, it must connect to those two
    known_conns <- reduce2(
      dir_conns,
      names(dir_conns),
      \(a, b, s) paste0(a, ifelse(!is.na(b) & b, matrix(s, width, height), "")),
      .init = ""
    )

    k_tiles <- get_trace(known_conns)

    tiles <- ifelse(!is.na(k_tiles), k_tiles, a_tiles)
    tiles <- matrix(tiles, height, width)
    tiles <- grow_matrix(tiles, border = NA, width, height)
    board_pos <- !is.na(tiles) & check_board == "."

    check_board[board_pos] <- tiles[board_pos]

    prev_check <- curr_check
  }

  score_board <- check_board[ 2L:(height+1L), 2L:(width+1L)]

  get_print_time(score_board, width, height)
}

check_dir_for_conn <- function(target_info, conns, width, height) {
  has_conn <- Reduce(
    function(lgl, type) lgl | conns[[type]],
    target_info[["tiles"]],
    init = FALSE
  )

  has_conn <- ifelse(conns[["."]], NA, has_conn)

  # back to main board scale
  row_start <- 2L + target_info[["row_offset"]]
  row_stop <- row_start + height - 1L

  col_start <- 2L + target_info[["col_offset"]]
  col_stop <- col_start + width - 1L

  has_conn <- has_conn[ row_start:row_stop, col_start:col_stop ]

  has_conn
}

# F 7 L J | -
get_trace <- function(dir_str) {
  lookup <- c(
    "dr" = "F",
    "ul" = "J",
    "dl" = "7",
    "ur" = "L",
    "ud" = "|",
    "lr" = "-"
  )

  lookup[dir_str]
}

grow_matrix <- function(M, border, width, height) {
  h_border <- rep(border, width)
  M <- rbind(h_border, M, h_border)

  v_border <- rep(border, height + 2L)
  M <- cbind(v_border, M, v_border)

  dimnames(M) <- NULL

  M
}

get_print_time <- function(score_board, width, height) {
  lookup <- c(
    "|" = 2,
    "-" = 3,
    "F" = 5,
    "7" = 7,
    "L" = 11,
    "J" = 13
  )

  score <- matrix(lookup[score_board], height, width)

  factor <- expand.grid((1:height) - 1, 1000 * (1:width - 1L))
  factor <- factor[[1]] + factor[[2]] + 1
  factor <- matrix(factor, height, width)

  score <- score * factor

  sum(score, na.rm = TRUE)
}
