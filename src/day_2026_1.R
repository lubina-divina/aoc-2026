# Advent of Code  2026  - Day  1

input <- readLines("inputs/2026-12-1.txt")
inp <- input

# Part 1
most_common <- c()
while (length(most_common) < 3) {
  freq <- table(input)
  most_frequent <- names(freq)[which.max(freq)]
  input <- input[input != most_frequent]
  if (most_frequent == "") {
    next
  }
  most_common <- c(most_common, as.integer(most_frequent))
}
prod(most_common)

# Part 2
least_common <- c()
while (length(least_common) < 3) {
  freq <- table(inp)
  least_frequent <- names(freq)[which.min(freq)]
  inp <- inp[inp != least_frequent]
  if (least_frequent == "") {
    next
  }
  least_common <- c(least_common, as.integer(least_frequent))
}
prod(least_common)
