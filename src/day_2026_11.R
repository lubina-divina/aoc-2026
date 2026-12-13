# Advent of Code  2026  - Day  11

input <- readLines("inputs/2026-12-11.txt")
# input <- readLines("inputs/11ex.txt")

# Part 1
cur <- 2026
for (inst in input) {
  inst <- substr(inst, 7, nchar(inst))
  if (grepl(" if ", inst)) {
    inst_cond <- strsplit(inst, " if acc ")[[1]]
    inst <- inst_cond[1]
    cond <- inst_cond[2]
    num <- as.numeric(substr(cond, 3, nchar(cond)))
    if (grepl("<", cond)) {
      if (cur >= num) {
        next
      }
    } else {
      if (cur <= num) {
        next
      }
    }
  }
  if (grepl("acc +", inst)) {
    num <- as.numeric(strsplit(inst, " + ", fixed = TRUE)[[1]][2])
    cur <- cur + num
  } else if (grepl("- acc", inst)) {
    num <- as.numeric(strsplit(inst, " - ", fixed = TRUE)[[1]][1])
    cur <- num - cur
  } else {
    stop("Unknown instruction pattern: ", inst)
  }
}
cur

# Part 2
print("Part 2:")
cur <- c(2026)
len_input <- length(input)
debug_part2 <- FALSE
pb <- txtProgressBar(min = 0, max = len_input - 1, initial = 0, style = 3)

for (idx in 0:(len_input - 1)) {
  setTxtProgressBar(pb,  idx)
  inst <- input[len_input - idx]
  inst <- substr(inst, 7, nchar(inst))
  if (debug_part2) {
    print(paste(inst, "SOLS:", paste(cur, collapse = ",")))
  }

  next_cur <- c()
  for (c in cur) {
    check <- c()
    c_inst <- inst
    if (grepl(" if ", c_inst)) {
      inst_cond <- strsplit(c_inst, " if acc ")[[1]]
      c_inst <- inst_cond[1]
      cond <- inst_cond[2]
      num <- as.numeric(substr(cond, 3, nchar(cond)))
      if (grepl("<", cond)) {
        if (c >= num) {
          next_cur <- c(next_cur, c)
          check <- list("<", num)
        }
      } else {
        if (c <= num) {
          next_cur <- c(next_cur, c)
          check <- list(">", num)
        }
      }
    }
    if (grepl("acc +", c_inst)) {
      num <- as.numeric(strsplit(c_inst, " + ", fixed = TRUE)[[1]][2])
      pot <- c - num
    } else if (grepl("- acc", c_inst)) {
      num <- as.numeric(strsplit(c_inst, " - ", fixed = TRUE)[[1]][1])
      pot <- num - c
    } else {
      stop("Unknown instruction pattern: ", inst)
    }
    if (length(check) > 0) {
      if (check[[1]] == "<") {
        if (pot >= check[[2]]) {
          next
        }
      } else {
        if (pot <= check[[2]]) {
          next
        }
      }
    }
    if (! pot %in% next_cur) {
      next_cur <- c(next_cur, pot)
    }
  }
  cur <- next_cur
}
close(pb)
print(paste("Number of solutions:", length(cur)))
