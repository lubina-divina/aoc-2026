# Advent of Code  2026  - Day  12
do_example <- TRUE
if (do_example) {
  input <- readLines("inputs/12ex.txt")
} else {
  input <- readLines("inputs/2026-12-12.txt")
}

# Part 1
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

get_connections_and_steps <- function(m, start) {
  pot_ends <- positions[positions != start]
  connections <- list()
  for (pot_end in pot_ends) {
    steps <- get_steps(m, start, pot_end)
    if (steps > 0) {
      connections[[pot_end]] <- steps
    }
  }
  connections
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
  top_connections <- get_connections_and_steps(mundane_map, "T")
  bottom_connections <- get_connections_and_steps(mundane_map, "B")
  left_connections <- get_connections_and_steps(mundane_map, "L")
  right_connections <- get_connections_and_steps(mundane_map, "R")
  rooms[[room_name]] <- list(
    recursive_map = recursive_map,
    mundane_map = mundane_map,
    t = top_connections,
    b = bottom_connections,
    l = left_connections,
    r = right_connections
  )
}
# build recursion map
map <- rooms[["T"]]$recursive_map
max_recursions <- 3
for (i in 1:max_recursions) {
  new_map <- matrix(NA, nrow = room_len ** (i + 1), ncol = room_len ** (i + 1))
  for (j in seq_len(nrow(map))) {
    for (k in seq_len(ncol(map))) {
      r <- ((j - 1) * room_len + 1):(j * room_len)
      c <- ((k - 1) * room_len + 1):(k * room_len)
      rn <- map[j, k]
      new_map[r, c] <- rooms[[rn]]$recursive_map
    }
  }
  map <- new_map
}

# find shortest way through entire map
state <- list()
visited <- list()
for (i in seq_len(nrow(map))) {
  state[[length(state) + 1]] <- list(
    row = i,
    col = 1,
    side = "L",
    steps = 0
  )
  visited[paste(1, i, "L", sep = ",")] <- 0
}
while (length(state) > 0) {
  next_idx <- which.min(vapply(state, function(item) as.numeric(item$steps), numeric(1)))
  cur <- state[[next_idx]]
  state <- state[-next_idx]
  cur_row <- cur$row
  cur_col <- cur$col
  cur_side <- cur$side
  cur_steps <- cur$steps
  cur_key <- paste(cur_row, cur_col, cur_side, sep = ",")
  if (cur_key %in% names(visited) && cur_steps > visited[[cur_key]]) {
    next
  }
  cur_room <- map[cur_row, cur_col]
  next_steps <- rooms[cur_room][[1]][tolower(cur_side)][[1]]
  for (next_step in names(next_steps)) {
    extra_steps <- next_steps[[next_step]]
    tot_steps <- cur_steps + extra_steps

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
      if (new_row > nrow(map)) {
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
      if (new_col > ncol(map)) {
        p1_steps <- min(p1_steps, tot_steps)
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

print(paste("Steps of part 1:", p1_steps))
if (do_example) {
  if (p1_steps == 19472200) {
    print("Solution of part 1 of example is correct.")
  } else {
    print(paste("You should get", 19472200, "but your part 1 resulted in", p1_steps))
  }
}

# Part 2

