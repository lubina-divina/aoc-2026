# Advent of Code  2026  - Day  4

input <- readLines("inputs/2026-12-4.txt")

for (cur_part in 1:2) {
  paste("Part", cur_part)
  if (cur_part == 2) {
    input <- paste(input, collapse = "")
  }

  instructions <- 0

  for (i in input) {
    solved <- FALSE
    cur_len <- 0
    while (!solved) {
      cur_len <- cur_len + 1
      solved <- TRUE
      cur_instruction <- substr(i, 1, cur_len)
      tot_iter <- ceiling(nchar(i) / cur_len)
      for (j in 1:(tot_iter - 1)) {
        j_inst <- substr(i, j * cur_len + 1, (j + 1) * cur_len )
        for (cur_char in 1:cur_len) {
          i_char <- substr(cur_instruction, cur_char, cur_char)
          j_char <- substr(j_inst, cur_char, cur_char)
          if (i_char == j_char) {
            next
          } else if (i_char == "?") {
            substr(cur_instruction, cur_char, cur_char) <- j_char
          } else if (j_char == "?") {
            next
          } else if (j_char == "") {
            next
          } else {
            solved <- FALSE
            break
          }
        }
        if (!solved) {
          break
        }
      }
      if (solved) {
        instructions <- instructions + cur_len
        print(cur_instruction)
      }
    }
  }
  print(instructions)
}
