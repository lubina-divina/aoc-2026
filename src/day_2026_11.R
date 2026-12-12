# Advent of Code  2026  - Day  11

input <- readLines("inputs/2026-12-11.txt")
input <- readLines("inputs/11ex.txt")

# Part 1
cur <- 2026
for (inst in input) {
  inst <- substr(inst, 7, nchar(inst))
  print(paste(inst, cur))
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

