# Advent of Code  2026  - Day  9

input <- readLines("inputs/2026-12-9.txt")
# input <- readLines("inputs/9ex2.txt")
# input <- readLines("inputs/9ex.txt")

# Part 1
microseconds <- 0
nrows <- length(input)
ncols <- nchar(input[1])

get_shape_time <- function(cur_char) {
  if (cur_char == "|") {
    2
  } else if (cur_char == "-") {
    3
  } else if (cur_char == "F") {
    5
  } else if (cur_char == "7") {
    7
  } else if (cur_char == "L") {
    11
  } else if (cur_char == "J") {
    13
  } else {
    0
  }
}

possible_shapes <- matrix(vector("list", nrows * ncols), nrow = nrows, ncol = ncols)
for (r in 1:nrows) {
  for (c in 1:ncols) {
    tile <- substr(input[r], c, c)
    possible_shapes[[r, c]] <- if (tile == ".") {
      strsplit("|-F7LJ", "")[[1]]
    } else if (tile == "#") {
      character()
    } else {
      tile
    }
  }
}

# time_input <- readLines("inputs/9timeex.txt")
for (r in 1:nrows) {
  for (c in 1:ncols) {
    tile <- substr(input[r], c, c)
    position_factor <- 1 + (r - 1) + (c - 1) * 1000
    shape_time <- get_shape_time(tile)
    microseconds <- microseconds + shape_time * position_factor
  }
}

while (TRUE) {
  changed <- FALSE
  for (r in 1:nrows) {
    for (c in 1:ncols) {
      tile <- substr(input[r], c, c)
      if (tile != ".") {
        next
      }
      old_possibilities <- possible_shapes[[r, c]]
      possibilities <- old_possibilities
      if (r == 1) {
        possibilities <- possibilities[possibilities %in% c("-", "F", "7")]
      } else {
        tile_above <- substr(input[r - 1], c, c)
        if (tile_above %in% c("#", "-", "L", "J")) {  # can not go up
          possibilities <- possibilities[possibilities %in% c("-", "F", "7")]
        } else if (tile_above %in% c("|", "F", "7")) {  # must go up
          possibilities <- possibilities[possibilities %in% c("|", "L", "J")]
        } else {  # tile is . and check possibilities to further narrow down
          above_possible_shapes <- possible_shapes[[r - 1, c]]
          if (all(above_possible_shapes %in% c("#", "-", "L", "J"))) {
            possibilities <- possibilities[possibilities %in% c("-", "F", "7")]
          } else if (all(above_possible_shapes %in% c("|", "F", "7"))) {
            possibilities <- possibilities[possibilities %in% c("|", "L", "J")]
          }
        }
      }
      if (r == nrows) {
        possibilities <- possibilities[possibilities %in% c("-", "L", "J")]
      } else {
        tile_below <- substr(input[r + 1], c, c)
        if (tile_below %in% c("#", "-", "F", "7")) { # can not go down
          possibilities <- possibilities[possibilities %in% c("-", "L", "J")]
        } else if (tile_below %in% c("|", "L", "J")) { # must go down
          possibilities <- possibilities[possibilities %in% c("|", "F", "7")]
        } else {
          below_possible_shapes <- possible_shapes[[r + 1, c]]
          if (all(below_possible_shapes %in% c("#", "-", "F", "7"))) {
            possibilities <- possibilities[possibilities %in% c("-", "L", "J")]
          } else if (all(below_possible_shapes %in% c("|", "L", "J"))) {
            possibilities <- possibilities[possibilities %in% c("|", "F", "7")]
          }
        }
      }
      if (c == 1) {
        possibilities <- possibilities[possibilities %in% c("|", "L", "F")]
      } else {
        tile_left <- substr(input[r], c - 1, c - 1)
        if (tile_left %in% c("#", "|", "J", "7")) { # can not go left
          possibilities <- possibilities[possibilities %in% c("|", "L", "F")]
        } else if (tile_left %in% c("-", "L", "F")) { # must go left
          possibilities <- possibilities[possibilities %in% c("-", "7", "J")]
        } else {
          left_possible_shapes <- possible_shapes[[r, c - 1]]
          if (all(left_possible_shapes %in% c("#", "|", "J", "7"))) {
            possibilities <- possibilities[possibilities %in% c("|", "L", "F")]
          } else if (all(left_possible_shapes %in% c("-", "L", "F"))) {
            possibilities <- possibilities[possibilities %in% c("-", "7", "J")]
          }
        }
      }
      if (c == ncols) {
        possibilities <- possibilities[possibilities %in% c("|", "J", "7")]
      } else {
        tile_right <- substr(input[r], c + 1, c + 1)
        if (tile_right %in% c("#", "|", "L", "F")) { # can not go right
          possibilities <- possibilities[possibilities %in% c("|", "7", "J")]
        } else if (tile_right %in% c("-", "7", "J")) { # must go right
          possibilities <- possibilities[possibilities %in% c("-", "L", "F")]
        } else {
          right_possible_shapes <- possible_shapes[[r, c + 1]]
          if (all(right_possible_shapes %in% c("#", "|", "L", "F"))) {
            possibilities <- possibilities[possibilities %in% c("|", "7", "J")]
          } else if (all(right_possible_shapes %in% c("-", "7", "J"))) {
            possibilities <- possibilities[possibilities %in% c("-", "L", "F")]
          }
        }
      }
      if (!identical(possibilities, old_possibilities)) {
        possible_shapes[[r, c]] <- possibilities
        changed <- TRUE
      }
      if (length(possibilities) == 1) {
        substr(input[r], c, c) <- possibilities[[1]]
        position_factor <- 1 + (r - 1) + (c - 1) * 1000
        shape_time <- get_shape_time(possibilities[[1]])
        microseconds <- microseconds + shape_time * position_factor
      } else if (length(possibilities) == 0) {
        substr(input[r], c, c) <- "#"
      }
    }
  }
  if (!changed) {
    break
  }
}
# cat(input, sep = "\n")
microseconds

# Part 2

