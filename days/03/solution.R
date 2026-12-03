library(magrittr)

# Part 1 and 2
square_finder <- function(df, with_rotation = FALSE) {
  dplyr::cross_join(df, df, suffix = c("_a", "_b")) %>%
    dplyr::filter(
      row_a != row_b | col_a != col_b,
      with_rotation | row_a == row_b | col_a == col_b
    ) %>%
    dplyr::mutate(
      row_c = row_a + (col_b - col_a),
      col_c = col_a - (row_b - row_a),
      row_d = row_b + (col_b - col_a),
      col_d = col_b - (row_b - row_a)
    ) %>%
    dplyr::semi_join(df, by = c("row_c" = "row", "col_c" = "col")) %>%
    dplyr::semi_join(df, by = c("row_d" = "row", "col_d" = "col")) %>% 
    nrow(.) / 4
}

# Load data
df <- 
  readr::read_lines("data/day_03.txt") %>%  
  stringr::str_split(pattern = "", simplify = TRUE) %>% 
  { which(. == "#", arr.ind = TRUE) } %>% 
  tibble::as_tibble() %>% 
  dplyr::arrange(row, col)

# Solution 1
df %>% square_finder()

# Solution 2
df %>% square_finder(with_rotation = TRUE)