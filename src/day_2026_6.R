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
goal_node <- "2026"
known_points <- list(
  "1" = c(47, 30),
  "2" = c(29, 59),
  "3" = c(56, 35)
)

node_names <- names(connections)

bfs_distances <- function(start) {
  distances <- setNames(rep(NA_integer_, length(node_names)), node_names)
  distances[start] <- 0L
  queue <- character(length(node_names))
  queue[1] <- start
  head <- 1L
  tail <- 1L

  while (head <= tail) {
    current <- queue[head]
    head <- head + 1L
    unvisited <- connections[[current]][is.na(distances[connections[[current]]])]
    if (length(unvisited) > 0) {
      distances[unvisited] <- distances[current] + 1L
      queue[seq.int(tail + 1L, tail + length(unvisited))] <- unvisited
      tail <- tail + length(unvisited)
    }
  }
  distances
}

corner_distances <- setNames(lapply(corners, bfs_distances), corners)
# get pairs of corners that are neighbours, not diagonally opposite
corner_pairs <- list()
for (pair in combn(corners, 2, simplify = FALSE)) {
  if (corner_distances[[pair[1]]][pair[2]] == square_length - 1L) {
    corner_pairs[[length(corner_pairs) + 1L]] <- pair
    corner_pairs[[length(corner_pairs) + 1L]] <- rev(pair)
  }
}

known_coordinates <- do.call(rbind, known_points)

embeddings <- list()
for (pair in corner_pairs) {
  # assume first corner (pair index 1) is at (0,0) and second corner (pair index 2) is at (square_length - 1, 0)
  from_first <- corner_distances[[pair[1]]]
  from_second <- corner_distances[[pair[2]]]
  # derive coordinates from distances to the two corners, point p (x,y)
  # from_first = x + y
  # from_second = (square_length - 1 - x) + y
  # solve for x and y:
  x <- (square_length - 1L + from_first - from_second) / 2
  y <- (from_first + from_second - (square_length - 1L)) / 2

  coordinates <- cbind(x = x, y = y)
  translation <- known_coordinates["1", ] - coordinates["1", ]
  coordinates <- sweep(coordinates, 2, translation, "+")
  if (all(coordinates[rownames(known_coordinates), ] == known_coordinates)) {
    embeddings[[length(embeddings) + 1L]] <- coordinates
    break
  }
}

coordinates <- embeddings[[1]]
goal_position <- coordinates[goal_node, ]

print(paste("Goal coordinates:", goal_position["x"], goal_position["y"]))
