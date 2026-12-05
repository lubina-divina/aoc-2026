# Advent of Code  2026  - Day  5

input <- readLines("inputs/2026-12-5.txt")

# Part 1
nums <- list(0)
buttons <- strsplit(input, split = " ")[[1]]
max_presses <- 3

decimal_to_octal <- function(decimal_num) {
  octal_num <- character(0)
  while (decimal_num > 0) {
    remainder <- decimal_num %% 8
    octal_num <- c(remainder, octal_num)
    decimal_num <- decimal_num %/% 8
  }
  oct_str <- paste(octal_num, collapse = "")
  if (oct_str == "") {
    0
  } else {
    as.integer(oct_str)
  }
}


for (i in 1:max_presses) {
  next_nums <- list()
  for (button in buttons) {
    for (cur_num in nums) {
      if (button == "[bksp]") {
        res <- cur_num %/% 10
      } else if (button == "[oct]") {
        res <- decimal_to_octal(cur_num)
      } else if (grepl(button, "->")) {
        start_and_end <- strsplit(substr(button, 2, nchar(button) - 1), "->")[[1]]
        start <- start_and_end[1]
        end <- start_and_end[2]
        cur_num_str <- as.character(cur_num)
        res_str <- ""
        for (j in 1:nchar(cur_num_str)) {
          cur_char <- substr(cur_num_str, j, j)
          if (cur_char == start) {
            res_str <- paste(res_str, end, sep = "")
          } else {
            res_str <- paste(res_str, cur_char, sep = "")
          }
        }
        res <- as.integer(res_str)
      } else if (grepl(button, "/")) {
        denom <- substr(button, 3, nchar(button) - 1)
        denom <- as.integer(denom)
        res <- cur_num %/% denom
      } else if (grepl(button, "*")) {
        mult <- substr(button, 3, nchar(button) - 1)
        mult <- as.integer(mult)
        res <- cur_num * mult
      } else {
        res <- cur_num * 10 + as.integer(substr(button, 2, nchar(button) - 1))
      }
      if (! res %in% nums  && ! res %in% next_nums) {
        next_nums <- append(next_nums, res)
      }
    }
  }
  nums <- c(nums, next_nums)
}
sort(unlist(nums))
do.call(sum, nums)

# Part 2
nums <- list(0)
dist_nums <- list(0)

while (length(nums) > 0) {
  next_nums <- list()
  cur_num <- nums[[1]][1]
  nums <- nums[-1]
  for (button in buttons) {
    if (button == "[bksp]") {
      res <- cur_num %/% 10
    } else if (button == "[oct]") {
      res <- decimal_to_octal(cur_num)
    } else if (grepl(button, "->")) {
      start_and_end <- strsplit(substr(button, 2, nchar(button) - 1), "->")[[1]]
      start <- start_and_end[1]
      end <- start_and_end[2]
      cur_num_str <- as.character(cur_num)
      res_str <- ""
      for (j in 1:nchar(cur_num_str)) {
        cur_char <- substr(cur_num_str, j, j)
        if (cur_char == start) {
          res_str <- paste(res_str, end, sep = "")
        } else {
          res_str <- paste(res_str, cur_char, sep = "")
        }
      }
      res <- as.integer(res_str)
    } else if (grepl(button, "/")) {
      denom <- substr(button, 3, nchar(button) - 1)
      denom <- as.integer(denom)
      res <- cur_num %/% denom
    } else if (grepl(button, "*")) {
      mult <- substr(button, 3, nchar(button) - 1)
      mult <- as.integer(mult)
      res <- cur_num * mult
    } else {
      res <- cur_num * 10 + as.integer(substr(button, 2, nchar(button) - 1))
    }
    if (res > 9999) {
      next
    }
    if (! res %in% nums  && ! res %in% next_nums && ! res %in% dist_nums) {
      next_nums <- append(next_nums, res)
      dist_nums <- append(dist_nums, res)
    }
  }
  nums <- c(nums, next_nums)
}
do.call(sum, dist_nums)
