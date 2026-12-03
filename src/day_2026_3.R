# Advent of Code  2026  - Day  3

input <- readLines("inputs/2026-12-3.txt")

# Part 1
rows <- length(input)
cols <- nchar(input[1])

c <- 0

for (ac in 1:(cols - 1)) {
  for (ar in 1:(rows - 1)) {
    if (substr(input[ar], ac, ac) == ".") {
      next
    }
    for (bc in (ac + 1):cols) {
      if (substr(input[ar], bc, bc) == ".") {
        next
      }
      for (cr in (ar + 1):rows) {
        if (substr(input[cr], ac, ac) == ".") {
          next
        } else if (substr(input[cr], bc, bc) == ".") {
          next
        } else if (cr - ar != bc - ac) {
          next
        } else {
          c <- c + 1
        }
      }
    }
  }
}

c

# Part 2

c <- 0

for (ac in 1:(cols - 1)) {
  for (ar in 1:(rows - 1)) {
    if (substr(input[ar], ac, ac) == ".") {
      next
    }
    for (bc in (ac + 1):cols) {
      for (br in ar:rows) {
        if (substr(input[br], bc, bc) == ".") {
          next
        }
        cr <- ar + bc - ac
        cc <- ac - (br - ar)
        if (cr <= rows && 0 < cc && substr(input[cr], cc, cc) == "#") {
          dr <- br + cr - ar
          dc <- cc + bc - ac
          if (
            0 < dr && dr <= rows && 0 < dc && dc <= cols &&
              substr(input[dr], dc, dc) == "#"
          ) {
            print(c(ac, ar, bc, br, cc, cr, dc, dr))
            c <- c + 1
          }
        }
      }
    }
  }
}

c
