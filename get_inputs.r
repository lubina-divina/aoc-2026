# Getting inputs for Advent of Code
# Run with: Rscript get_inputs.r [year [day]]
# If omitted, year and day default to the current date.
# advent of code is always in December, so month will always be 12
# input file is saved in the inputs folder as "{year}-{month}-{day}.txt"
# https://adventofcode.com/{year}/day/{day}/input --cookie "session=(session)"
# get session from session.env file
library(httr2)

args <- commandArgs(trailingOnly = TRUE)
usage <- "Usage: Rscript get_inputs.r [year [day]]"

if (length(args) > 2L) {
  stop(usage, call. = FALSE)
}

parse_argument <- function(value, name) {
  if (!grepl("^[0-9]+$", value)) {
    stop(name, " must be a positive integer.\n", usage, call. = FALSE)
  }

  parsed <- suppressWarnings(as.integer(value))
  if (is.na(parsed) || parsed < 1L) {
    stop(name, " must be a positive integer.\n", usage, call. = FALSE)
  }
  parsed
}

current_date <- Sys.Date()
year <- as.integer(format(current_date, "%Y"))
month <- 12
day <- as.integer(format(current_date, "%d"))

if (length(args) >= 1L) {
  year <- parse_argument(args[[1L]], "year")
}
if (length(args) == 2L) {
  day <- parse_argument(args[[2L]], "day")
}

session <- readLines("session.env", warn = FALSE)
if (length(session) != 1L || !nzchar(session[[1L]])) {
  stop("session.env must contain the Advent of Code session cookie.", call. = FALSE)
}

url <- paste0("https://adventofcode.com/", year, "/day/", day, "/input")

req <- request(url) |> req_cookies_set(session = session[[1L]])
res <- req_perform(req)

if (res$status_code == 200) {
  input <- resp_body_string(res)
  dir.create("inputs", showWarnings = FALSE)
  writeLines(input, paste0("inputs/", year, "-", month, "-", day, ".txt"))
  message("Input saved to inputs/", year, "-", month, "-", day, ".txt")
} else {
  message("Failed to get input. Status code: ", res$status_code)
}

# if an input is successfully read, create a skeleton R script for the day
if (res$status_code == 200) {
  script_path <- paste0("src/", "day_", year, "_", day, ".R")
  if (!file.exists(script_path)) {
    dir.create("src", showWarnings = FALSE)
    file.create(script_path)
    writeLines(c(
      paste("# Advent of Code ", year, " - Day ", day),
      "",
      paste0("input <- readLines(\"inputs/", year, "-", month, "-", day, ".txt\")"),
      "",
      "# Part 1",
      "",
      "# Part 2",
      ""
    ), script_path)
    message("Skeleton script created at ", script_path)
  } else {
    message("Skeleton script already exists at ", script_path)
  }
}
