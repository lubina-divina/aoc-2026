# Advent of Code  2026  - Day  7

input <- readLines("inputs/2026-12-7.txt")
exinput <- readLines("inputs/7ex.txt")

known_values <- list()
cur_input <- as.list(input)
found <- FALSE
num_stop <- 1

is_part2 <- TRUE
if (is_part2) {
  goal <- "X"
} else {
  goal <- "SHOVEL"
}

add_between_equivalences <- function(input) {
  new_input <- c()
  equi_vars <- list()
  for (i in input) {
    if (grepl(" is between ", i)) {
      var1_rest <- strsplit(i, " is between ")[[1]]
      var1 <- var1_rest[1]
      var2_var3 <- strsplit(var1_rest[2], " and ")[[1]]
      var2 <- var2_var3[1]
      var3 <- var2_var3[2]
      var1_var3 <- paste(sort(c(var1, var3)), collapse = "-")
      if (var1_var3 %in% names(equi_vars)) {
        for (var2_equiv in equi_vars[[var1_var3]]) {
          new_input <- c(new_input, paste(var2, " is +0,-0 from ", var2_equiv, sep = ""))
        }
        equi_vars[[var1_var3]] <- c(equi_vars[[var1_var3]], var2)
      } else {
        equi_vars[[var1_var3]] <- c(var2)
      }
      var1_var2 <- paste(sort(c(var1, var2)), collapse = "-")
      if (var1_var2 %in% names(equi_vars)) {
        for (var3_equiv in equi_vars[[var1_var2]]) {
          new_input <- c(new_input, paste(var3, " is +0,-0 from ", var3_equiv, sep = ""))
        }
        equi_vars[[var1_var2]] <- c(equi_vars[[var1_var2]], var3)
      } else {
        equi_vars[[var1_var2]] <- c(var3)
      }
      var2_var3 <- paste(sort(c(var2, var3)), collapse = "-")
      if (var2_var3 %in% names(equi_vars)) {
        for (var1_equiv in equi_vars[[var2_var3]]) {
          new_input <- c(new_input, paste(var1, " is +0,-0 from ", var1_equiv, sep = ""))
        }
        equi_vars[[var2_var3]] <- c(equi_vars[[var2_var3]], var1)
      } else {
        equi_vars[[var2_var3]] <- c(var1)
      }
    }
  }
  return(c(input, new_input))
}

add_between_and_from_new_from <- function(input) {
  # a between relationship can be expressed as 2A - B - C = 0
  # If A - B = k, then C - A = k.
  # If B - C = l, then A - B = -l/2 and A - C = l/2.
  new_input <- c()
  betweens <- list()
  froms <- list()
  for (i in input) {
    if (grepl(" is between ", i)) {
      var1_rest <- strsplit(i, " is between ")[[1]]
      var1 <- var1_rest[1]
      var2_var3 <- strsplit(var1_rest[2], " and ")[[1]]
      var2 <- var2_var3[1]
      var3 <- var2_var3[2]
      if (var1 %in% names(betweens)) {
        betweens[[var1]] <- c(betweens[[var1]], list(c(var2, var3)))
      } else {
        betweens[[var1]] <- list(c(var2, var3))
      }
    } else if (grepl(" from ", i)) {
      var1_rest <- strsplit(i, " is ")[[1]]
      var1 <- var1_rest[1]
      oper_var2 <- strsplit(var1_rest[2], " from ")[[1]]
      oper <- strsplit(oper_var2[1], ",")[[1]]
      var2 <- oper_var2[2]
      if (paste(var1, var2, sep = "-") %in% names(froms)) {
        froms[[paste(var1, var2, sep = "-")]] <- c(froms[[paste(var1, var2, sep = "-")]], oper)
      } else {
        froms[[paste(var1, var2, sep = "-")]] <- list(oper)
      }
      if (paste(var2, var1, sep = "-") %in% names(froms)) {
        froms[[paste(var2, var1, sep = "-")]] <- c(froms[[paste(var2, var1, sep = "-")]], -as.integer(oper))
      } else {
        froms[[paste(var2, var1, sep = "-")]] <- list(-as.integer(oper))
      }
    }
  }
  for (var1 in names(betweens)) {
    for (pair in betweens[[var1]]) {
      var2 <- pair[1]
      var3 <- pair[2]
      if (paste(var1, var2, sep = "-") %in% names(froms)) {
        oper1 <- froms[[paste(var1, var2, sep = "-")]][[1]]
        new_input <- c(new_input, paste(var3, "is", paste(oper1, collapse = ","), "from", var1))
      }
      if (paste(var1, var3, sep = "-") %in% names(froms)) {
        oper2 <- froms[[paste(var1, var3, sep = "-")]][[1]]
        new_input <- c(new_input, paste(var2, "is", paste(oper2, collapse = ","), "from", var1))
      }
      if (paste(var2, var3, sep = "-") %in% names(froms)) {
        oper3 <- as.numeric(froms[[paste(var2, var3, sep = "-")]][[1]])
        new_input <- c(
          new_input,
          paste(var1, "is", paste(-oper3 / 2, collapse = ","), "from", var2),
          paste(var1, "is", paste(oper3 / 2, collapse = ","), "from", var3)
        )
      }
    }
  }
  return(c(input, new_input))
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
        new_loc <- old_loc + as.numeric(oper)
        known_values[[var1]] <- new_loc
        remove_indices <- c(remove_indices, idx)
        if (var1 == goal) {
          found <- TRUE
          break
        }
      } else if (var1 %in% names(known_values)) {
        new_loc <- known_values[[var1]]
        old_loc <- new_loc - as.numeric(oper)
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
  if (is.null(remove_indices) || length(remove_indices) == 0) {
    if (num_stop == 1) {
      num_stop <- num_stop + 1
      cur_input <- add_between_equivalences(cur_input)
      next
    } else if (num_stop == 2) {
      num_stop <- num_stop + 1
      cur_input <- add_between_and_from_new_from(cur_input)
      next
    } else {
      print("No further progress can be made. Attempting to solve the linear system.")
      equations <- list()
      vars <- character()

      for (row in input) {
        if (grepl(" is at ", row, fixed = TRUE)) {
          parts <- strsplit(row, " is at ", fixed = TRUE)[[1]]
          vars <- c(vars, parts[1])
          equations[[length(equations) + 1]] <- list(
            type = "at",
            a = parts[1],
            value = as.integer(strsplit(parts[2], ",", fixed = TRUE)[[1]])
          )
        } else if (grepl(" from ", row, fixed = TRUE)) {
          parts <- strsplit(row, " is ", fixed = TRUE)[[1]]
          relation <- strsplit(parts[2], " from ", fixed = TRUE)[[1]]
          vars <- c(vars, parts[1], relation[2])
          equations[[length(equations) + 1]] <- list(
            type = "from",
            a = parts[1],
            b = relation[2],
            value = as.integer(strsplit(relation[1], ",", fixed = TRUE)[[1]])
          )
        } else {
          parts <- strsplit(row, " is between ", fixed = TRUE)[[1]]
          endpoints <- strsplit(parts[2], " and ", fixed = TRUE)[[1]]
          vars <- c(vars, parts[1], endpoints)
          equations[[length(equations) + 1]] <- list(
            type = "between",
            a = parts[1],
            b = endpoints[1],
            c = endpoints[2]
          )
        }
      }

      vars <- unique(vars)
      coefficients <- matrix(0, nrow = length(equations), ncol = length(vars),
                             dimnames = list(NULL, vars))
      coordinates <- matrix(0, nrow = length(equations), ncol = 2)

      for (i in seq_along(equations)) {
        equation <- equations[[i]]
        if (equation$type == "at") {
          coefficients[i, equation$a] <- 1
          coordinates[i, ] <- equation$value
        } else if (equation$type == "from") {
          coefficients[i, equation$a] <- 1
          coefficients[i, equation$b] <- -1
          coordinates[i, ] <- equation$value
        } else {
          coefficients[i, equation$a] <- 2
          coefficients[i, equation$b] <- -1
          coefficients[i, equation$c] <- -1
        }
      }

      solution <- qr.solve(coefficients, coordinates)
      goal_row <- match(goal, vars)
      if (is.na(goal_row)) {
        stop("Goal not found in the linear system.")
      }
      known_values[[goal]] <- as.integer(round(solution[goal_row, ]))
      break
    }
  }
  cur_input <- cur_input[-remove_indices]
}
known_values[[goal]]
