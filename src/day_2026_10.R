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
  for (r in seq_len(row(robot_indices))) {
    robot_index <- robot_indices[r, ]
    state <- list(list(robot_index, 0))
    distances <- list()
    shelters <- list()
    while (length(state) > 0) {
      cur_pos <- state[[1]][1][[1]]
      dist <- state[[1]][2][[1]]
      state <- state[-1]
      for (step in steps) {
        next_pos <- cur_pos + step
        nr <- next_pos[1]
        nc <- next_pos[2]
        if (0 > nr || 0 > nc || nr > num_rows || nc > num_cols) {
          next
        } else if (region_map[[nr, nc]] == "#") {
          next
        }
      }
    }
  }
  paste("Region instructions are", region_instructions)
  instructions <- instructions * region_instructions
}
instructions

# Part 2

