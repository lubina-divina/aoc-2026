# Advent of Code  2026  - Day  2

input <- readLines("inputs/2026-12-2.txt")

# Part 1
cur <- "r"
waypoints <- c("r", "o", "y", "g", "b", "v")
distance <- 0
for (i in strsplit(input[1], "")[[1]]) {
  nd <- match(i, waypoints) - match(cur, waypoints)
  if (nd < 1) {
    distance <- distance + nd + 6
  } else {
    distance <- distance + nd
  }
  cur <- i
}
distance

"Part2"
# Part 2
all_inputs <- c("rybryb", "vrvbvg", "groovyyoyo", "roygbvroygbvroygbv", input[1])

for (cur_input in all_inputs) {
  print(cur_input)
  input_list <- strsplit(cur_input, "")[[1]]
  cur <- "r"
  distance <- 0

  for (i in seq_along(input_list)) {
    cur_pos <- match(cur, waypoints)
    for (dist in seq(6, 1, -1)) {
      cur_index <- (cur_pos + dist) %% 6
      if (cur_index == 0) {
        cur_index <- 6
      }
      w <- waypoints[cur_index]
      if (w %in% input_list) {
        distance <- distance + dist
        first_occ <- match(w, input_list)
        input_list <- input_list[-first_occ]
        cur <- w
        break
      }
    }
  }
  print(distance)
}
