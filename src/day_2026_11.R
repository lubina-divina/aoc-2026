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
cur <- matrix(c(2026, 2026), ncol = 2)
len_input <- length(input)
debug_part2 <- FALSE
pb <- txtProgressBar(min = 0, max = len_input - 1, initial = 0, style = 3)

clip_intervals <- function(intervals, lower = -Inf, upper = Inf) {
  if (nrow(intervals) == 0) {
    return(intervals)
  }
  lo <- pmax(intervals[, 1], lower)
  hi <- pmin(intervals[, 2], upper)
  keep <- lo <= hi
  cbind(lo[keep], hi[keep])
}

merge_intervals <- function(intervals) {
  if (nrow(intervals) == 0) {
    return(matrix(numeric(0), ncol = 2))
  }
  intervals <- intervals[order(intervals[, 1], intervals[, 2]), , drop = FALSE]
  group <- cumsum(c(TRUE, intervals[-1, 1] > cummax(intervals[-nrow(intervals), 2]) + 1))
  cbind(
    vapply(split(intervals[, 1], group), min, numeric(1)),
    vapply(split(intervals[, 2], group), max, numeric(1))
  )
}

for (idx in seq_len(len_input)) {
  setTxtProgressBar(pb, idx - 1)
  inst <- input[len_input - idx + 1]
  inst_parts <- strsplit(inst, " if acc ", fixed = TRUE)[[1]]
  operation <- substr(inst_parts[1], 7, nchar(inst_parts[1]))
  if (debug_part2) {
    print(paste(inst, "INTERVALS:", paste(apply(cur, 1, paste, collapse = ".."), collapse = ",")))
  }

  if (startsWith(operation, "acc + ")) {
    num <- as.numeric(sub("^acc \\+ ", "", operation))
    reverse_operation <- "shift"
  } else if (grepl(" - acc$", operation)) {
    num <- as.numeric(sub(" - acc$", "", operation))
    reverse_operation <- "reflect"
  } else {
    stop("Unknown instruction pattern: ", inst)
  }

  skipped <- matrix(numeric(0), ncol = 2)
  executed_range <- c(-Inf, Inf)
  if (length(inst_parts) == 2) {
    condition <- strsplit(inst_parts[2], " ", fixed = TRUE)[[1]]
    threshold <- as.numeric(condition[2])
    if (condition[1] == "<") {
      skipped <- clip_intervals(cur, lower = threshold)
      if (reverse_operation == "shift") {
        executed_range[2] <- threshold + num - 1
      } else {
        executed_range[1] <- num - threshold + 1
      }
    } else {
      skipped <- clip_intervals(cur, upper = threshold)
      if (reverse_operation == "shift") {
        executed_range[1] <- threshold + num + 1
      } else {
        executed_range[2] <- num - threshold - 1
      }
    }
  }

  next_intervals <- list(skipped)
  source <- clip_intervals(cur, executed_range[1], executed_range[2])
  if (reverse_operation == "shift") {
    next_intervals[[length(next_intervals) + 1]] <- source - num
  } else {
    next_intervals[[length(next_intervals) + 1]] <- cbind(num - source[, 2], num - source[, 1])
  }
  cur <- merge_intervals(do.call(rbind, next_intervals))
}
close(pb)
print(paste("Number of solutions:", sum(cur[, 2] - cur[, 1] + 1)))
