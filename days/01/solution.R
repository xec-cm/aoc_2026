library(magrittr)

# Part 1
more_common <- function(df, n = 1, .col = "id") {
  df %>% 
    dplyr::count(!!dplyr::sym(.col), sort = TRUE) %>% 
    dplyr::slice_head(n = n) %>% 
    dplyr::pull(.col)
}

# Part 2
least_common <- function(df, n = 1, .col = "id") {
  df %>% 
    dplyr::count(!!dplyr::sym(.col), sort = TRUE) %>% 
    dplyr::slice_tail(n = n) %>% 
    dplyr::pull(.col)
}

# Load data
df <- readr::read_tsv("data/day_01.txt", col_names = "id", show_col_types = FALSE)

# Solution Part 1
more_common(df, n = 3) %>% prod()

# Solution Part 2
least_common(df, n = 3) %>% prod()
