# Advent of Code  2026  - Day  6

input <- readLines("inputs/2026-12-6.txt")
ex_input <- readLines("inputs/6.txt")

# Part 1
connections <- list()

add_edges <- function(src, dest, edges) {
  if (src %in% names(edges)) {
    edges[[src]] <- c(edges[[src]], dest)
  } else {
    edges[[src]] <- dest
  }
  edges
}

for (inp in input) {
  lr <- strsplit(inp, "-")[[1]]
  l <- lr[[1]]
  conns <- strsplit(lr[[2]], ",")[[1]]
  connections <- add_edges(l, conns, connections)
  for (cur_conn in conns) {
    connections <- add_edges(cur_conn, l, connections)
  }
}
# get square length
square_length <- sqrt(length(connections))
# find four corners (only ones with only 2 connections)
corners <- names(connections)[sapply(connections, length) == 2]
# flood fill from each corner until middle is reached to find the middle point
middle <- c()
for (corner in corners) {
  visited <- c()
  state <- c(corner)
  for (i in 1:(square_length - 1)) {
    next_state <- c()
    for (cur in state) {
      visited <- c(visited, cur)
      next_state <- c(next_state, connections[[cur]])
    }
    state <- setdiff(next_state, visited)
  }
  middle <- c(middle, state)
}
# find the most frequent middle point
middle_point <- names(sort(table(middle), decreasing = TRUE))[1]
middle_point

# Part 2
# calculate the distance from each known node to node 2026
distances <- c()
goal_node <- "2026"
dist_nodes <- c("1", "2", "3", middle_point)

calc_distance <- function(start, goal, connections) {
  # use connections for distance exploration
  visited <- c()
  state <- c(start)
  distance <- 0
  found <- FALSE
  while (TRUE) {
    next_state <- c()
    for (cur in state) {
      visited <- c(visited, cur)
      if (cur == goal_node) {
        return(distance)
        found <- TRUE
        break
      }
      next_state <- c(next_state, connections[[cur]])
    }
    if (found) {
      break
    }
    state <- setdiff(next_state, visited)
    distance <- distance + 1
  }
}

for (i in dist_nodes) {
  cur_dist <- calc_distance(i, goal_node, connections)
  print(paste("Distance from node", i, "to goal node:", cur_dist))
  distances <- c(distances, cur_dist)
}
pos_node_1 <- c(47, 30)
pos_node_2 <- c(29, 59)
pos_node_3 <- c(56, 35)
# known positions of the nodes 1 2 3 and the known manhattan distances to goal node
# let the position of the goal node be (x, y)
# we have the following equations:
# |x - pos_node_1[1]| + |y - pos_node_1[2]| = distances[1]
# |x - pos_node_2[1]| + |y - pos_node_2[2]| = distances[2]
# |x - pos_node_3[1]| + |y - pos_node_3[2]| = distances[3]
print(paste("Square length:", square_length))
# the problem is that the square coordinates are not 1-indexed, so need to use middle point
middle_distances <- c()
for (i in dist_nodes) {
  middle_distances <- c(middle_distances, calc_distance(i, middle_point, connections))
}
middle_candidates <- expand.grid(
  mx = seq.int(pos_node_1[1] - middle_distances[1], pos_node_1[1] + middle_distances[1]),
  my = seq.int(pos_node_1[2] - middle_distances[1], pos_node_1[2] + middle_distances[1])
)
middle_candidates <- middle_candidates[
  abs(middle_candidates$mx - pos_node_1[1]) + abs(middle_candidates$my - pos_node_1[2]) == middle_distances[1] &
    abs(middle_candidates$mx - pos_node_2[1]) + abs(middle_candidates$my - pos_node_2[2]) == middle_distances[2] &
    abs(middle_candidates$mx - pos_node_3[1]) + abs(middle_candidates$my - pos_node_3[2]) == middle_distances[3],
]
if (nrow(middle_candidates) == 0) {
  stop("No middle-point coordinates match the known Manhattan distances")
}
print(paste("Middle point candidates:", nrow(middle_candidates)))
for (corner in corners) {
  print(paste("Distance from corner", corner, "to middle point:", calc_distance(corner, middle_point, connections)))
}

center_index <- floor(square_length / 2)
offsets <- unique(data.frame(
  x = middle_candidates$mx - center_index,
  y = middle_candidates$my - center_index
))
goal_positions <- data.frame(x = integer(), y = integer())
for (i in seq_len(nrow(offsets))) {
  x_offset <- offsets$x[i]
  y_offset <- offsets$y[i]
  for (x in seq.int(x_offset, x_offset + square_length - 1)) {
    for (y in seq.int(y_offset, y_offset + square_length - 1)) {
      if (abs(x - pos_node_1[1]) + abs(y - pos_node_1[2]) == distances[1] &&
          abs(x - pos_node_2[1]) + abs(y - pos_node_2[2]) == distances[2] &&
          abs(x - pos_node_3[1]) + abs(y - pos_node_3[2]) == distances[3]) {
        goal_positions <- rbind(goal_positions, data.frame(x = x, y = y))
      }
    }
  }
}
goal_positions <- unique(goal_positions)
if (nrow(goal_positions) == 0) {
  stop("No goal coordinates match the known Manhattan distances")
} else if (nrow(goal_positions) == 1) {
  stop(paste("Found goal coordinates at:", goal_positions$x[1], goal_positions$y[1]))
}
dist_middle_to_goal <- calc_distance(middle_point, goal_node, connections)
for (i in seq_len(nrow(goal_positions))) {
  
  print(paste("Goal node position is:", goal_positions$x[i], goal_positions$y[i]))
}
