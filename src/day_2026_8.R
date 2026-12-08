# Advent of Code  2026  - Day  8

input <- readLines("inputs/2026-12-8.txt")
ex_input <- readLines("inputs/8ex.txt")
cur_input <- input

# Part 1
seed <- strsplit(cur_input[1], ": ")[[1]][2]
pass_start <- as.integer(strsplit(cur_input[2], ": ")[[1]][2])
pass_length <- as.integer(strsplit(cur_input[3], ": ")[[1]][2])

password <- seed
n <- 1
while (nchar(password) < pass_start + pass_length) {
  addition <- substr(password, n, n + n - 1)
  splits <- strsplit(addition, "")[[1]]
  reversed <- rev(splits)
  addition <- paste(reversed, collapse = "")
  password <- paste(password, addition, sep = "")
  n <- n + 1
}
substr(password, pass_start, pass_start + pass_length - 1)

# Part 2
pass_start <- pass_start + 100000000000000
# at step n it is appended the reversed string of password[n:n+n-1]
# which means that to get the last n characters of the password it suffices
# to get the password until 2n + 1

# seed_length + n * (n+1) / 2 >= pass_start + pass_length
# use pq formula
end_n <- -0.5 + sqrt(0.25 + 2 * pass_start + 2 * pass_length - 2 * nchar(seed))
end_n <- ceiling(end_n)

n <- 1
password <- seed
# calculate offset from the end of the password to the end of the entire password string
extra_char <- (end_n + 1) * end_n / 2 + nchar(seed) - pass_start - pass_length + 1
while (nchar(password) < end_n + extra_char + pass_length) {
  addition <- substr(password, n, n + n - 1)
  splits <- strsplit(addition, "")[[1]]
  reversed <- rev(splits)
  addition <- paste(reversed, collapse = "")
  password <- paste(password, addition, sep = "")
  n <- n + 1
}
rev_password <- substr(password, end_n + extra_char, end_n + extra_char + pass_length - 1)
splits <- strsplit(rev_password, "")[[1]]
reversed <- rev(splits)
paste(reversed, collapse = "")
