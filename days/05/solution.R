library(magrittr)

# Functions
reachable <- function(codes, max_presses = Inf, limit = Inf) {
  discovered <- 0
  to_explore <- 0
  presses <- 0L

  while (length(to_explore) > 0L && presses < max_presses) {
    results <- 
      to_explore %>% 
      purrr::map(function(start) { 
        purrr::map_dbl(codes, ~ compute(.x, value = start, limit = limit))
      })
      
    to_explore <- setdiff(unlist(results, use.names = FALSE), discovered)
    discovered <- c(discovered, to_explore)
    presses <- presses + 1L
  }

  discovered
}

compute <- function(vct, value = 0, limit = Inf) {
  for (i in seq_along(vct)) {
    previous <- value
    v_char <- stringr::str_extract_all(vct[i], "[0-9]+", simplify = TRUE)
    v <- as.numeric(v_char)
    
    if (stringr::str_detect(vct[i], "^\\[[0-9]+\\]$")) {
      if (value == 0) value <- v else value <- paste0(value, v)
    }
    if (stringr::str_detect(vct[i], "[-][>]")) {
      value <- stringr::str_replace_all(as.character(value), v_char[1], v_char[2])
    }
    if (stringr::str_detect(vct[i], "[*]")) { value <- value * v }
    if (stringr::str_detect(vct[i], "[/]")) { value <- floor(value / v) }
    if (stringr::str_detect(vct[i], "oct")) { value <- sprintf("%o", value) }
    if (stringr::str_detect(vct[i], "bksp")) {
      vc <- as.character(value)
      value <- dplyr::case_when(
        stringr::str_count(vc) >= 2 ~ stringr::str_sub(vc, end = -2), 
        TRUE ~ "0"
      )
    }
    value <- as.numeric(value)
    if (value > 9999) { value <- previous }
  }
  value
}

# Load data
codes <- readr::read_lines("data/day_05.txt") %>% stringr::str_split(pattern = " ", simplify = TRUE)

# Part 1
sum(reachable(codes, max_presses = 3))

# Part 2
sum(reachable(codes, limit = 9999))

