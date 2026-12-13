# Advent of Code  2026  - Day  12
do_example <- TRUE
if (do_example) {
  input <- readLines("inputs/12ex.txt")
} else {
  input <- readLines("inputs/2026-12-12.txt")
}

# Part 1
steps <- 0
room_len <- nchar(input[[3]])

# build rooms
rooms <- list()
room_sections <- split(input[input != ""], cumsum(input == "")[input != ""])
room_sections <- unname(room_sections)
for (i in 0:(length(room_sections) / 3 - 1)) {
  room_name <- strsplit(room_sections[[3 * i + 1]], "\"", fixed = TRUE)[[1]][2]
  recursive_map <- do.call(rbind, strsplit(room_sections[[3 * i + 2]], ""))
  mundane_map <- do.call(rbind, strsplit(room_sections[[3 * i + 3]], ""))
  rooms[[room_name]] <- list(
    recursive_map = recursive_map,
    mundane_map = mundane_map
  )
}
# build recursion map
map <- rooms[["T"]]$recursive_map
max_recursions <- 8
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

print(paste("Steps of part 1:", steps))
if (do_example) {
  if (steps == 19472200) {
    print("Solution of part 1 of example is correct.")
  } else {
    print(paste("You should get", 19472200, "but your part 1 resulted in", steps))
  }
}

# Part 2

