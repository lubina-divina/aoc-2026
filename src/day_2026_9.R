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

# get microseconds of already placed tiles
for (r in 1:nrows) {
  for (c in 1:ncols) {
    tile <- substr(input[r], c, c)
    position_factor <- 1 + (r - 1) + (c - 1) * 1000
    shape_time <- get_shape_time(tile)
    microseconds <- microseconds + shape_time * position_factor
  }
}

update_possibilities <- function(possibilities, r, c, tile) {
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
  possibilities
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
      possibilities <- update_possibilities(possibilities, r, c, tile)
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
microseconds

# Part 2
fill_circuit <- function(t, ro, co, circs, cur_num, grid, is_start) {
  if (t %in% c("|", "L", "J") && is_start) {
    if (ro == 1) {
      circs
    }
    next_t <- substr(grid[ro - 1], co, co)
    if (next_t == ".") {
      circs[[ro - 1, co]] <- cur_num
    } else if (next_t != "#") {
      circs[[ro - 1, co]] <- cur_num
      next_start <- next_t %in% c("|", "7")
      circs <- fill_circuit(next_t, ro - 1, co, circs, cur_num, grid, next_start)
    }
  } else if ((t %in% c("-", "7") && is_start) || (t == "J" && !is_start)) {
    if (co == 1) {
      circs
    }
    next_t <- substr(grid[ro], co - 1, co - 1)
    if (next_t == ".") {
      circs[[ro, co - 1]] <- cur_num
    } else if (next_t != "#") {
      circs[[ro, co - 1]] <- cur_num
      circs <- fill_circuit(next_t, ro, co - 1, circs, cur_num, grid, TRUE)
    }
  } else if ((t %in% c("|", "7") && !is_start) || (t == "F" && is_start)) {
    if (ro == nrows) {
      circs
    }
    next_t <- substr(grid[ro + 1], co, co)
    if (next_t == ".") {
      circs[[ro + 1, co]] <- cur_num
    } else if (next_t != "#") {
      circs[[ro + 1, co]] <- cur_num
      circs <- fill_circuit(next_t, ro + 1, co, circs, cur_num, grid, FALSE)
    }
  } else if (t %in% c("-", "F", "L") && !is_start) {
    if (co == ncols) {
      circs
    }
    next_t <- substr(grid[ro], co + 1, co + 1)
    if (next_t == ".") {
      circs[[ro, co + 1]] <- cur_num
    } else if (next_t != "#") {
      circs[[ro, co + 1]] <- cur_num
      next_start <- next_t == "J"
      circs <- fill_circuit(next_t, ro, co + 1, circs, cur_num, grid, next_start)
    }
  }
  circs
}
# figure out currently connected parts
circuits <- matrix(NA, nrow = nrows, ncol = ncols)
circuit_num <- 0
for (r in 1:nrows) {
  for (c in 1:ncols) {
    tile <- substr(input[r], c, c)
    if (tile != "." && tile != "#" && is.na(circuits[[r, c]])) {
      circuits[[r, c]] <- circuit_num
      circuits <- fill_circuit(tile, r, c, circuits, circuit_num, input, TRUE)
      circuits <- fill_circuit(tile, r, c, circuits, circuit_num, input, FALSE)
      circuit_num <- circuit_num + 1
    }
  }
}
max_circuits <- circuit_num

get_neighbours <- function(shape, r, c) {
  if (shape == "|") {
    list(c(r - 1, c), c(r + 1, c))
  } else if (shape == "-") {
    list(c(r, c - 1), c(r, c + 1))
  } else if (shape == "F") {
    list(c(r + 1, c), c(r, c + 1))
  } else if (shape == "7") {
    list(c(r, c - 1), c(r + 1, c))
  } else if (shape == "L") {
    list(c(r - 1, c), c(r, c + 1))
  } else if (shape == "J") {
    list(c(r - 1, c), c(r, c - 1))
  } else {
    stop("Unknown pipe shape: ", shape, ". Can not get neighbours.")
  }
}

while (any(grepl(".", input, fixed = TRUE))) {
  for (r in 1:nrows) {
    for (c in 1:ncols) {
      tile <- substr(input[r], c, c)
      if (tile != ".") {
        next
      }
      old_possibilities <- possible_shapes[[r, c]]
      possibilities <- old_possibilities
      possibilities <- update_possibilities(possibilities, r, c, tile)
      cur_circuit <- circuits[[r, c]]
      if (circuit_num > 0 && length(possibilities) > 1) {
        # only keep shapes that do not create a closed connection to the same circuit
        possibilities <- possibilities[vapply(
          possibilities, function(shape) {
            neighbours <- get_neighbours(shape, r, c)
            n1 <- neighbours[[1]]
            n2 <- neighbours[[2]]
            is.na(circuits[n1[1], n1[2]]) || is.na(circuits[n2[1], n2[2]]) || circuits[n1[1], n1[2]] != circuits[n2[1], n2[2]]
          }, logical(1)
        )]
      }
      if (!identical(possibilities, old_possibilities)) {
        possible_shapes[[r, c]] <- possibilities
      }
      if (length(possibilities) == 1) {
        substr(input[r], c, c) <- possibilities[[1]]
        neighbours <- get_neighbours(possibilities[[1]], r, c)
        n1 <- neighbours[[1]]
        n2 <- neighbours[[2]]
        if (is.na(cur_circuit)) {
          cur_circuit <- circuits[n1[1], n1[2]]
          if (is.na(cur_circuit)) {
            cur_circuit <- circuits[n2[1], n2[2]]
          }
          if (is.na(cur_circuit)) {
            cur_circuit <- max_circuits + 1
            max_circuits <- cur_circuit
            circuit_num <- circuit_num + 1
          }
          circuits[r, c] <- cur_circuit
        }
        if (is.na(circuits[n1[1], n1[2]])) {
          circuits[n1[1], n1[2]] <- cur_circuit
        }
        if (is.na(circuits[n2[1], n2[2]])) {
          circuits[n2[1], n2[2]] <- cur_circuit
        }
        if (circuits[n1[1], n1[2]] != cur_circuit) {
          circuit_num <- circuit_num - 1
          other_circuit <- circuits[n1[1], n1[2]]
          circuits[circuits == other_circuit] <- cur_circuit
        }
        if (circuits[n2[1], n2[2]] != cur_circuit) {
          circuit_num <- circuit_num - 1
          other_circuit <- circuits[n2[1], n2[2]]
          circuits[circuits == other_circuit] <- cur_circuit
        }
        position_factor <- 1 + (r - 1) + (c - 1) * 1000
        shape_time <- get_shape_time(possibilities[[1]])
        microseconds <- microseconds + shape_time * position_factor
      } else if (length(possibilities) == 0) {
        substr(input[r], c, c) <- "#"
      }
    }
  }
}
microseconds
