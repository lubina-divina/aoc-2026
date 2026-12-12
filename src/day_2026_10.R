# Advent of Code  2026  - Day  10

input <- readLines("inputs/2026-12-10.txt")
# input <- readLines("inputs/10ex.txt")

# Part 1
instructions <- 1
steps <- list(c(-1, 0), c(1, 0), c(0, -1), c(0, 1))
# split the input into regions (each region is separated by a blank line)
regions <- split(input[input != ""], cumsum(input == "")[input != ""])
regions <- unname(regions)
# iterate over regions
for (region in regions) {
  region_instructions <- 0
  region_map <- do.call(rbind, strsplit(region, ""))
  num_rows <- nrow(region_map)
  num_cols <- ncol(region_map)
  robot_indices <- which(region_map == "@", arr.ind = TRUE)
  shelter_distances <- list()
  for (r in seq_len(nrow(robot_indices))) {
    robot_index <- robot_indices[r, ]
    start_key <- paste(robot_index[1], robot_index[2], sep = ",")
    state <- list(list(position = robot_index, distance = 0))
    distances <- list()
    distances[[start_key]] <- 0
    while (length(state) > 0) {
      cur_pos <- state[[1]]$position
      dist <- state[[1]]$distance
      state <- state[-1]
      for (step in steps) {
        next_pos <- cur_pos + step
        nr <- next_pos[1]
        nc <- next_pos[2]
        if (nr < 1 || nc < 1 || nr > num_rows || nc > num_cols) {
          next
        }
        if (region_map[nr, nc] == "#") {
          next
        }
        next_key <- paste(nr, nc, sep = ",")
        next_distance <- dist + 1
        if (!is.null(distances[[next_key]]) &&
              distances[[next_key]] <= next_distance) {
          next
        }
        distances[[next_key]] <- next_distance
        state[[length(state) + 1]] <- list(
          position = next_pos,
          distance = next_distance
        )
        if (region_map[nr, nc] == "S") {
          shelter <- shelter_distances[[next_key]]
          if (is.null(shelter)) {
            shelter <- list()
          }
          shelter[[length(shelter) + 1]] <- c(r, next_distance)
          shelter_distances[[next_key]] <- shelter
        }
      }
    }
  }
  for (shelter_distance in shelter_distances) {
    if (length(shelter_distance) == 1) {
      region_instructions <- region_instructions + shelter_distance[[1]][2]
    } else {
      print("Can not handle it yet! Aarght")
    }
  }
  paste("Region instructions are", region_instructions)
  instructions <- instructions * region_instructions
}
instructions

# Part 2
instructions <- 1

PriorityQueue <- function() {
  priorities <- numeric()
  values <- list()
  insert <- function(priority, value) {
    index <- length(priorities) + 1L
    priorities[index] <<- priority
    values[[index]] <<- value
    while (index > 1L) {
      parent <- index %/% 2L
      if (priorities[parent] <= priorities[index]) {
        break
      }
      tmp_priority <- priorities[parent]
      priorities[parent] <<- priorities[index]
      priorities[index] <<- tmp_priority
      tmp_value <- values[[parent]]
      values[[parent]] <<- values[[index]]
      values[[index]] <<- tmp_value
      index <- parent
    }
  }
  pop <- function() {
    result <- values[[1]]
    last <- length(priorities)
    if (last == 1L) {
      priorities <<- numeric()
      values <<- list()
      return(result)
    }

    priorities[1] <<- priorities[last]
    values[[1]] <<- values[[last]]
    priorities <<- priorities[-last]
    values <<- values[-last]
    index <- 1L
    size <- length(priorities)
    repeat {
      left <- index * 2L
      if (left > size) {
        break
      }
      right <- left + 1L
      child <- if (right <= size && priorities[right] < priorities[left]) {
        right
      } else {
        left
      }
      if (priorities[index] <= priorities[child]) {
        break
      }
      tmp_priority <- priorities[index]
      priorities[index] <<- priorities[child]
      priorities[child] <<- tmp_priority
      tmp_value <- values[[index]]
      values[[index]] <<- values[[child]]
      values[[child]] <<- tmp_value
      index <- child
    }
    result
  }
  empty <- function() length(priorities) == 0
  list(insert = insert, pop = pop, empty = empty)
}

state_key <- function(robot_pos) {
  paste(robot_pos, collapse = ",")
}

for (region in regions) {
  region_instructions <- 0
  region_map <- do.call(rbind, strsplit(region, ""))
  num_rows <- nrow(region_map)
  num_cols <- ncol(region_map)
  robot_indices <- matrix(integer(), ncol = 2)
  shelter_indices <- which(region_map == "S", arr.ind = TRUE)
  for (s in seq_len(nrow(shelter_indices))) {
    shelter_index <- shelter_indices[s, ]
    start_key <- paste(shelter_index[1], shelter_index[2], sep = ",")
    state <- list(list(position = shelter_index, distance = 0))
    distances <- list()
    distances[[start_key]] <- 0
    region_map[shelter_index[1], shelter_index[2]] <- 0
    while (length(state) > 0) {
      cur_pos <- state[[1]]$position
      dist <- state[[1]]$distance
      state <- state[-1]
      for (step in steps) {
        next_pos <- cur_pos + step
        nr <- next_pos[1]
        nc <- next_pos[2]
        if (nr < 1 || nc < 1 || nr > num_rows || nc > num_cols) {
          next
        }
        if (region_map[nr, nc] == "#") {
          next
        } else if (region_map[nr, nc] == "@") {
          robot_indices <- rbind(robot_indices, c(nr, nc))
        }
        next_key <- paste(nr, nc, sep = ",")
        next_distance <- dist + 1
        if (!is.null(distances[[next_key]]) &&
              distances[[next_key]] <= next_distance) {
          next
        }
        distances[[next_key]] <- next_distance
        state[[length(state) + 1]] <- list(
          position = next_pos,
          distance = next_distance
        )
        region_map[nr, nc] <- next_distance
      }
    }
  }

  walkable <- which(region_map != "#", arr.ind = TRUE)
  cell_ids <- matrix(0L, nrow = num_rows, ncol = num_cols)
  cell_ids[walkable] <- seq_len(nrow(walkable))
  num_cells <- nrow(walkable)
  moves <- matrix(rep(seq_len(num_cells), 4L), ncol = 4L)
  for (cell in seq_len(num_cells)) {
    for (direction in seq_along(steps)) {
      next_row <- walkable[cell, 1] + steps[[direction]][1]
      next_col <- walkable[cell, 2] + steps[[direction]][2]
      if (next_row >= 1 && next_col >= 1 &&
            next_row <= num_rows && next_col <= num_cols &&
            cell_ids[next_row, next_col] != 0L) {
        moves[cell, direction] <- cell_ids[next_row, next_col]
      }
    }
  }

  robot_positions <- cell_ids[robot_indices]
  shelter_positions <- cell_ids[shelter_indices]
  shelter_distances <- matrix(
    Inf,
    nrow = num_cells,
    ncol = length(shelter_positions)
  )
  for (s in seq_along(shelter_positions)) {
    distance <- rep(Inf, num_cells)
    queue <- integer(num_cells)
    start <- shelter_positions[s]
    distance[start] <- 0
    queue[1] <- start
    head <- 1L
    tail <- 1L
    while (head <= tail) {
      current <- queue[head]
      head <- head + 1L
      for (next_cell in moves[current, ]) {
        if (next_cell != current && is.infinite(distance[next_cell])) {
          distance[next_cell] <- distance[current] + 1
          tail <- tail + 1L
          queue[tail] <- next_cell
        }
      }
    }
    shelter_distances[, s] <- distance
  }
  heuristic <- function(positions) {
    max(shelter_distances[cbind(positions, seq_along(positions))])
  }

  q <- PriorityQueue()
  start_key <- state_key(robot_positions)
  q$insert(heuristic(robot_positions), list(
    robot_pos = robot_positions,
    traveled = 0L,
    key = start_key
  ))
  best_traveled <- new.env(hash = TRUE, parent = emptyenv())
  assign(start_key, 0L, envir = best_traveled)
  while (!q$empty()) {
    cur <- q$pop()
    robot_pos <- cur$robot_pos
    traveled <- cur$traveled
    if (traveled != get(cur$key, envir = best_traveled, inherits = FALSE)) {
      next
    }
    if (identical(robot_pos, shelter_positions)) {
      region_instructions <- traveled
      break
    }

    for (direction in seq_along(steps)) {
      next_pos <- moves[robot_pos, direction]
      if (all(next_pos == robot_pos)) {
        next
      }

      next_key <- state_key(next_pos)
      next_traveled <- traveled + 1L
      if (!exists(next_key, envir = best_traveled, inherits = FALSE) ||
            next_traveled < get(next_key, envir = best_traveled, inherits = FALSE)) {
        assign(next_key, next_traveled, envir = best_traveled)
        q$insert(
          next_traveled + heuristic(next_pos),
          list(
            robot_pos = next_pos,
            traveled = next_traveled,
            key = next_key
          )
        )
      }
    }
  }
  print(paste("Region instructions are", region_instructions))
  instructions <- instructions * region_instructions
}
instructions
