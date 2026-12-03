library(magrittr)

# Part 1
get_row_pairs <- function(df) {
  unique(df$row) %>% 
    purrr::map_dfr(~ {
      df %>% 
        dplyr::filter(row == .x) %>% 
        dplyr::cross_join(., .) %>% 
        dplyr::filter(col.x < col.y) %>% 
        dplyr::mutate(id = paste0(1:nrow(.), "_", .x)) %>% 
        tidyr::pivot_longer(cols = 1:4, names_to = c(".value", "dot"), names_sep = "\\.") %>% 
        dplyr::select(-dot)
    })
}

count_squares <- function(candidates) {
  candidates %>% 
    dplyr::group_by(id) %>% 
    dplyr::mutate(diff = dplyr::last(col) - dplyr::first(col)) %>% 
    dplyr::mutate(row = row + dplyr::first(diff)) %>% 
    dplyr::ungroup() %>% 
    dplyr::inner_join(df, by = c("row", "col")) %>% 
    dplyr::anti_join(candidates, by = c("id", "row", "col")) %>% 
    dplyr::count(id) %>% 
    dplyr::filter(n == 2) %>% 
    nrow() 
}

# Part 2
count_rotated_squares <- function() {
  df %>% 
    dplyr::cross_join(., .) %>% 
    dplyr::filter(row.x != row.y & col.x != col.y) %>% 
    dplyr::filter(col.x < col.y & row.x < row.y) %>% 
    dplyr::mutate(
      r_diff = abs(row.x - row.y), 
      c_diff = abs(col.x - col.y),
      commb = paste0(pmin(r_diff, c_diff), "-", pmax(r_diff, c_diff))
    ) %>% 
    d
    dplyr::count(commb) %>% 
    dplyr::filter(n == 4) %>% 
    nrow()
}


df %>% get_row_pairs() %>% count_squares()




# Load Data
df <- readr::read_csv("data/day_03.txt", col_names = FALSE, show_col_types = FALSE)
df <- readr::read_csv("data/test.txt", col_names = FALSE, show_col_types = FALSE)

width <- stringr::str_length(df[1,1])
df <- 
  df %>% 
  dplyr::mutate(row = 1:width) %>% 
  tidyr::separate(col = X1, into = as.character(1:width), sep = "(?<=.)") %>% 
  tidyr::pivot_longer(cols = 1:width, names_to = "col") %>% 
  dplyr::mutate(col = as.numeric(col)) %>% 
  dplyr::filter(value == "#") %>% 
  dplyr::select(-value)

# Solution 1
df %>% get_row_pairs() %>% count_squares()










