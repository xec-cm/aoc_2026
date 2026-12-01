get_input <- function(day) {
  if (length(day) != 1L || !grepl("^(0?[1-9]|1[0-2])$", as.character(day))) {
    stop("Choose an Advent of Code 2026 day from 1 to 12.", call. = FALSE)
  }
  day <- as.integer(day)
  path <- file.path("data", sprintf("day_%02d.txt", day))
  if (!file.exists(path)) {
    bytes <- .aoc_download(day)
    .aoc_write_if_absent(path, bytes)
  }
  invisible(path)
}

setup_day <- function(day) {
  input <- get_input(day)
  folder <- file.path("days", sprintf("%02d", as.integer(day)))
  r_file <- file.path(folder, "solution.R")
  python_file <- file.path(folder, "solution.py")

  .aoc_write_if_absent(r_file, charToRaw(sprintf(
    'lines <- readLines("%s", encoding = "UTF-8")\n', input
  )))
  .aoc_write_if_absent(python_file, charToRaw(sprintf(
    paste0(
      'from pathlib import Path\n\n',
      'lines = Path("%s").read_text(encoding="utf-8").splitlines()\n'
    ),
    input
  )))

  invisible(list(input = input, r = r_file, python = python_file))
}

.aoc_download <- function(day) {
  unlock <- as.POSIXct(sprintf("2026-12-%02d 00:00:00", day), tz = "America/New_York")
  if (as.numeric(Sys.time()) < as.numeric(unlock)) {
    stop(sprintf("Day %d has not unlocked yet.", day), call. = FALSE)
  }

  session <- Sys.getenv("AOC_SESSION")
  contact <- Sys.getenv("AOC_CONTACT")
  if (!nzchar(session) || !nzchar(contact)) {
    stop("Set AOC_SESSION and AOC_CONTACT in your local .Renviron.", call. = FALSE)
  }

  url <- sprintf("https://adventofcode.com/2026/day/%d/input", day)
  handle <- curl::new_handle(
    cookie = paste0("session=", session),
    useragent = sprintf("aoc_2026 R input downloader (%s)", contact),
    followlocation = FALSE,
    timeout = 20
  )
  response <- curl::curl_fetch_memory(url, handle = handle)
  if (response$status_code != 200L) {
    stop(sprintf(
      "AoC returned HTTP %d for day %d. Check your session cookie.",
      response$status_code, day
    ), call. = FALSE)
  }
  plain_text <- grepl("^text/plain(;|$)", response$type, ignore.case = TRUE)
  if (!isTRUE(plain_text) || !length(response$content)) {
    stop("AoC did not return a non-empty plain-text input.", call. = FALSE)
  }
  response$content
}

.aoc_write_if_absent <- function(path, bytes) {
  if (file.exists(path)) return(invisible(path))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  staged <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(staged), add = TRUE)
  writeBin(bytes, staged)

  # Publish the complete file without replacing a copy created by another run.
  if (!suppressWarnings(file.link(staged, path)) && !file.exists(path)) {
    stop(sprintf("Could not save %s.", path), call. = FALSE)
  }
  invisible(path)
}
