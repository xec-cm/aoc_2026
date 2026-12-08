library(magrittr)

# Part 1
extract_pass <- function(inst) {
  seed <- inst[[1, 2]] %>% stringr::str_split("", simplify = TRUE)
  start <- inst[[2, 2]] %>% as.numeric()
  len <- inst[[3, 2]] %>% as.numeric()
  end_pos <- start + len - 1
  
  it <- 1
  while(length(seed) < end_pos) {
    seed <- c(seed, seed[it:(it + it - 1)] %>% rev())
    it <- it + 1
  }
  stringr::str_c(seed[start:end_pos], collapse = "")
}

# Part 2
fast_extract_pass <- function(inst, add = 0) {
  seed <- inst[[1, 2]] %>% stringr::str_split("", simplify = TRUE)
  seed_len <- length(seed)
  start <- inst[[2, 2]] %>% as.numeric() + add
  len <- inst[[3, 2]] %>% as.numeric()
  end_pos <- start + len - 1

  (start:end_pos) %>%
    purrr::map_chr(~ {
      while (.x > seed_len) {
        step <- ceiling((sqrt(1 + 8 * (.x - seed_len)) - 1) / 2)
        previous_len <- seed_len + step * (step - 1) / 2
        offset <- .x - previous_len
        .x <- 2 * step - offset
      }
      seed[.x]
    }) %>% stringr::str_c(collapse = "")
}

# Load data
inst <- readr::read_delim("data/day_08.txt", delim = ": ", col_names = FALSE, show_col_types = FALSE)

# Solution 1
extract_pass(inst)

# Solution 2
fast_extract_pass(inst, add = 1e+14)
