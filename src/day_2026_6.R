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
max_known_point <- max(sapply(known_points, function(x) max(x)))
grid <- matrix(vector("list", square_length^2), nrow = square_length + max_known_point, ncol = square_length + max_known_point)
# fill the grid starting with the three known points
for (node in names(known_points)) {
  pos <- known_points[[node]]
  state <- c(node)
  visited <- c()
  cur_dist <- 0
  # fill the grid with possible positions for each node
  while (length(visited) < length(connections)) {
    next_state <- c()
    for (cur in state) {
      visited <- c(visited, cur)
      next_state <- c(next_state, connections[[cur]])
    }
    # fill grid at pos +- cur_dist with state notes
    for (i in (-cur_dist):cur_dist) {
      for (j in (-cur_dist):cur_dist) {
        if (abs(i) + abs(j) != cur_dist) {
          next
        } else if (0 > pos[1] + i || pos[1] + i > nrow(grid) || 0 > pos[2] + j || pos[2] + j > ncol(grid)) {
          next
        }
        if (is.null(grid[[pos[1] + i, pos[2] + j]])) {
          grid[[pos[1] + i, pos[2] + j]] <- state
        } else {
          grid[[pos[1] + i, pos[2] + j]] <- intersect(grid[[pos[1] + i, pos[2] + j]], state)
        }
      }
    }
    state <- setdiff(next_state, visited)
    cur_dist <- cur_dist + 1
  }
}
# remove all columns and rows that are all NULL
grid <- grid[apply(grid, 1, function(x) !all(sapply(x, is.null))), ]
grid <- grid[, apply(grid, 2, function(x) !all(sapply(x, is.null)))]
print(grid)
