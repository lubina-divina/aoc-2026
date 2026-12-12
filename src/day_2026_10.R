# Advent of Code  2026  - Day  10

input <- readLines("inputs/2026-12-10.txt")
input <- readLines("inputs/10ex.txt")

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
  keys <<- values <<- NULL
  insert <- function(key, value) {
    temp <- c(keys, key)
    ord <- order(temp)
    keys <<- temp[ord]
    values <<- c(values, list(value))[ord]
  }
  pop <- function() {
    head <- values[[1]]
    values <<- values[-1]
    keys <<- keys[-1]
    return(head)
  }
  empty <- function() length(keys) == 0
  list(insert = insert, pop = pop, empty = empty)
}

state_key <- function(robot_pos) {
  positions <- apply(
    robot_pos,
    1,
    function(pos) paste(pos, collapse = ",")
  )
  paste(positions, collapse = ";")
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
  start_heuristic <- sum(as.integer(region_map[robot_indices]))
  q <- PriorityQueue()
  q$insert(start_heuristic, list(
    robot_pos = robot_indices,
    traveled = 0
  ))
  visited <- new.env(hash = TRUE, parent = emptyenv())
  while (!q$empty()) {
    cur <- q$pop()
    robot_pos <- cur$robot_pos
    traveled <- cur$traveled
    if (identical(dim(robot_pos), dim(shelter_indices)) &&
          all(robot_pos == shelter_indices)) {
      region_instructions <- traveled
      break
    }

    robot_key <- state_key(robot_pos)
    if (exists(robot_key, envir = visited, inherits = FALSE)) {
      next
    }
    assign(robot_key, TRUE, envir = visited)

    for (step in steps) {
      next_pos <- t(apply(robot_pos, 1, function(r_pos) {
        n_pos <- r_pos + step
        if (region_map[n_pos[1], n_pos[2]] == "#") {
          r_pos
        } else {
          n_pos
        }
      }))
      if (identical(next_pos, robot_pos)) {
        next
      }

      next_key <- state_key(next_pos)
      if (exists(next_key, envir = visited, inherits = FALSE)) {
        next
      }

      cur_heuristic <- sum(as.integer(region_map[next_pos]))
      q$insert(
        traveled + 1 + cur_heuristic,
        list(
          robot_pos = next_pos,
          traveled = traveled + 1
        )
      )
    }
  }
  print(paste("Region instructions are", region_instructions))
  instructions <- instructions * region_instructions
}
instructions
