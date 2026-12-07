# Advent of Code  2026  - Day  7

input <- readLines("inputs/2026-12-7.txt")
exinput <- readLines("inputs/7ex.txt")

known_values <- list()
cur_input <- as.list(input)
found <- FALSE

is_part2 <- TRUE
if (is_part2) {
  goal <- "X"
} else {
  goal <- "SHOVEL"
}

while (length(cur_input) > 0) {
  remove_indices <- c()
  for (idx in 1:length(cur_input)) {
    i <- cur_input[[idx]]
    if (grepl(" is at ", i)) {
      var_and_loc <- strsplit(i, " is at ")[[1]]
      var <- var_and_loc[1]
      loc <- strsplit(var_and_loc[2], ",")[[1]]
      known_values[[var]] <- as.integer(loc)
      remove_indices <- c(remove_indices, idx)
      if (var == goal) {
        found <- TRUE
        break
      }
    } else if (grepl(" from ", i)) {
      var1_rest <- strsplit(i, " is ")[[1]]
      var1 <- var1_rest[1]
      oper_var2 <- strsplit(var1_rest[2], " from ")[[1]]
      oper <- strsplit(oper_var2[1], ",")[[1]]
      var2 <- oper_var2[2]
      if (var2 %in% names(known_values)) {
        old_loc <- known_values[[var2]]
        new_loc <- old_loc + as.integer(oper)
        known_values[[var1]] <- new_loc
        remove_indices <- c(remove_indices, idx)
        if (var1 == goal) {
          found <- TRUE
          break
        }
      } else if (var1 %in% names(known_values)) {
        new_loc <- known_values[[var1]]
        old_loc <- new_loc - as.integer(oper)
        known_values[[var2]] <- old_loc
        remove_indices <- c(remove_indices, idx)
        if (var2 == goal) {
          found <- TRUE
          break
        }
      }
    } else {
      var1_rest <- strsplit(i, " is between ")[[1]]
      var1 <- var1_rest[1]
      var2_var3 <- strsplit(var1_rest[2], " and ")[[1]]
      var2 <- var2_var3[1]
      var3 <- var2_var3[2]
      if (var2 %in% names(known_values) && var3 %in% names(known_values)) {
        loc2 <- known_values[[var2]]
        loc3 <- known_values[[var3]]
        known_values[[var1]] <- (loc2 + loc3) / 2
        remove_indices <- c(remove_indices, idx)
        if (var1 == goal) {
          found <- TRUE
          break
        }
      } else if (var1 %in% names(known_values) && var3 %in% names(known_values)) {
        loc1 <- known_values[[var1]]
        loc3 <- known_values[[var3]]
        known_values[[var2]] <- 2 * loc1 - loc3
        remove_indices <- c(remove_indices, idx)
        if (var2 == goal) {
          found <- TRUE
          break
        }
      } else if (var1 %in% names(known_values) && var2 %in% names(known_values)) {
        loc1 <- known_values[[var1]]
        loc2 <- known_values[[var2]]
        known_values[[var3]] <- 2 * loc1 - loc2
        remove_indices <- c(remove_indices, idx)
        if (var3 == goal) {
          found <- TRUE
          break
        }
      }
    }
  }
  if (found) {
    break
  }
  cur_input <- cur_input[-remove_indices]
}
known_values[[goal]]
