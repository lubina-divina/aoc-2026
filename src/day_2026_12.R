# Advent of Code  2026  - Day  12
do_example <- FALSE
if (do_example) {
  input <- readLines("inputs/12ex.txt")
} else {
  input <- readLines("inputs/2026-12-12.txt")
}

# Part 1
library(memoise)

p1_steps <- Inf
room_len <- nchar(input[[3]])

positions <- c("T", "B", "L", "R")

get_position <- function(pos) {
  if (pos == "T") {
    c(1, (room_len %/% 2 + 1))
  } else if (pos == "B") {
    c(room_len, (room_len %/% 2 + 1))
  } else if (pos == "L") {
    c((room_len %/% 2 + 1), 1)
  } else if (pos == "R") {
    c((room_len %/% 2 + 1), room_len)
  } else {
    stop("Unknown position character:", pos)
  }
}

check_rooms_always_middle <- function(m) {
  if (m[1, (room_len / 2 + 1)] != ".") {
    stop("Room has top door not in the middle.")
  }
  if (m[(room_len / 2 + 1), 1] != ".") {
    stop("Room has left door not in the middle.")
  }
  if (m[room_len, (room_len / 2 + 1)] != ".") {
    stop("Room has bottom door not in the middle.")
  }
  if (m[(room_len / 2 + 1), room_len] != ".") {
    stop("Room has right door not in the middle.")
  }
}

directions <- list(c(-1, 0), c(1, 0), c(0, -1), c(0, 1))

get_steps <- function(m, start, end) {
  start_pos <- get_position(start)
  end_pos <- get_position(end)

  state <- list(start_pos)
  steps <- 0
  visited <- paste(start_pos, collapse = ",")
  while (length(state) > 0) {
    new_state <- list()
    steps <- steps + 1
    for (pos in state) {
      for (dir in directions) {
        new_pos <- pos + dir
        if (new_pos[1] < 1 || new_pos[1] > room_len || new_pos[2] < 1 || new_pos[2] > room_len) {
          next
        }
        if (m[new_pos[1], new_pos[2]] == "#") {
          next
        }
        new_pos_key <- paste(new_pos, collapse = ",")
        if (new_pos_key %in% visited) {
          next
        }
        if (all(new_pos == end_pos)) {
          return(steps)
        }
        visited <- c(visited, new_pos_key)
        new_state[[length(new_state) + 1]] <- new_pos
      }
    }
    state <- new_state
  }
  return(0)
}

build_distance_matrix <- function(m) {
  d <- matrix(Inf, nrow = length(positions), ncol = length(positions))
  for (r in 1:4) {
    for (c in 1:4) {
      if (r == c) {
        d[r, c] <- 0
      } else {
        pos_r <- positions[[r]]
        pos_c <- positions[[c]]
        steps <- get_steps(m, pos_r, pos_c)
        if (steps == 0) {
          next
        }
        d[r, c] <- steps
      }
    }
  }
  d
}

# build rooms
rooms <- list()
room_sections <- split(input[input != ""], cumsum(input == "")[input != ""])
room_sections <- unname(room_sections)
for (i in 0:(length(room_sections) / 3 - 1)) {
  room_name <- strsplit(room_sections[[3 * i + 1]], "\"", fixed = TRUE)[[1]][2]
  recursive_map <- do.call(rbind, strsplit(room_sections[[3 * i + 2]], ""))
  mundane_map <- do.call(rbind, strsplit(room_sections[[3 * i + 3]], ""))
  check_rooms_always_middle(mundane_map)
  distance_matrix <- build_distance_matrix(mundane_map)
  rooms[[room_name]] <- list(
    recursive_map = recursive_map,
    mundane_map = mundane_map,
    distance_matrix = distance_matrix
  )
}

calculate_distance_from_distance_matrix <- function(dist_mat, start_pos, end_pos) {
  start <- get_position(start_pos)
  state <- list()
  visited <- list()
  state[[1]] <- list(
    row = start[1],
    col = start[2],
    side = start_pos,
    steps = 0
  )
  visited[paste(start[1], start[2], start_pos, sep = ",")] <- 0
  while (length(state) > 0) {
    next_idx <- which.min(vapply(state, function(item) as.numeric(item$steps), numeric(1)))
    cur <- state[[next_idx]]
    state <- state[-next_idx]
    cur_row <- cur$row
    cur_col <- cur$col
    cur_side <- cur$side
    cur_p <- which(positions == cur_side)[[1]]
    cur_steps <- cur$steps
    cur_key <- paste(cur_row, cur_col, cur_side, sep = ",")
    if (cur_key %in% names(visited) && cur_steps > visited[[cur_key]]) {
      next
    }

    for (next_p in 1:4) {
      next_step <- positions[[next_p]]
      if (next_step == cur_side) {
        next
      }
      extra_steps <- dist_mat[[cur_row, cur_col]][cur_p, next_p]
      if (!is.finite(extra_steps)) {
        next
      }
      tot_steps <- cur_steps + extra_steps

      if (cur_row == 1 && next_step == "T" && end_pos == next_step) {
        return(tot_steps)
      } else if (cur_row == nrow(dist_mat) && next_step == "B" && end_pos == next_step) {
        return(tot_steps)
      } else if (cur_col == 1 && next_step == "L" && end_pos == next_step) {
        return(tot_steps)
      } else if (cur_col == ncol(dist_mat) && next_step == "R" && end_pos == next_step) {
        return(tot_steps)
      }

      if (next_step == "T") {
        new_row <- cur_row - 1
        new_col <- cur_col
        new_side <- "B"
        if (new_row < 1) {
          next
        }
      } else if (next_step == "B") {
        new_row <- cur_row + 1
        new_col <- cur_col
        new_side <- "T"
        if (new_row > nrow(dist_mat)) {
          next
        }
      } else if (next_step == "L") {
        new_row <- cur_row
        new_col <- cur_col - 1
        new_side <- "R"
        if (new_col < 1) {
          next
        }
      } else if (next_step == "R") {
        new_row <- cur_row
        new_col <- cur_col + 1
        new_side <- "L"
        if (new_col > ncol(dist_mat)) {
          next
        }
      } else {
        stop("Unknown next step", next_step)
      }

      new_key <- paste(new_row, new_col, new_side, sep = ",")
      new_key_alt <- paste(cur_row, cur_col, next_step, sep = ",")

      if (new_key %in% names(visited) && visited[[new_key]] < tot_steps + 1) {
        next
      }
      visited[new_key] <- tot_steps + 1
      visited[new_key_alt] <- tot_steps
      state[[length(state) + 1]] <- list(
        row = new_row,
        col = new_col,
        side = new_side,
        steps = tot_steps + 1
      )
    }
  }
  return(Inf)
}

memo_cdfdm <- memoise(calculate_distance_from_distance_matrix)

get_distances <- function(cur_map, cur_recursions) {
  distance_matrix <- matrix(data = vector("list", room_len * room_len), nrow = room_len, ncol = room_len)
  for (i in 1:room_len) {
    for (j in 1:room_len) {
      if (cur_recursions == 0) {
        distance_ij <- rooms[[cur_map[i, j]]]$distance_matrix
      } else {
        next_map <- rooms[[cur_map[i, j]]]$recursive_map
        distance_ij <- get_distances(next_map, cur_recursions - 1)
      }
      distance_matrix[[i, j]] <- distance_ij
    }
  }
  distances <- matrix(Inf, nrow = 4, ncol = 4)
  for (start_idx in 1:4) {
    for (end_idx in 1:4) {
      if (end_idx > start_idx) {
        distances[start_idx, end_idx] <- memo_cdfdm(distance_matrix, positions[[start_idx]], positions[[end_idx]])
      } else if (start_idx > end_idx) {
        distances[start_idx, end_idx] <- distances[end_idx, start_idx]
      }
    }
  }
  distances
}

get_distances <- memoise(get_distances)

# get first recursion map
map <- rooms[["T"]]$recursive_map
max_recursions <- 8
distances <- get_distances(map, max_recursions)
p1_steps <- distances[3, 4]  # distance left to right

print(paste("Steps of part 1:", p1_steps))
if (do_example) {
  if (p1_steps == 19472200) {
    print("Solution of part 1 of example is correct.")
  } else {
    print(paste("You should get", 19472200, "but your part 1 resulted in", p1_steps))
  }
}
