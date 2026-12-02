library(magrittr)

# Part 1
program_distance <- function(program, rail) {
  program <- program %>% stringr::str_split_1(pattern = "")
  distances <- c()
  pos <- "r"
  for (i in seq_along(program)) {
    wp <- program[i]
    f_pos <- dplyr::if_else(wp == "r", 6, rail[rail$wp == wp, 2][[1]][1])
    i_pos <-  rail[rail$wp == pos, 2][[1]][1]
    distance <- f_pos - i_pos 
    f_distance <- dplyr::case_when(
      distance == 0 ~ 6,
      distance < 0 ~ 6 + distance,
      TRUE ~ distance
    )
    distances <- c(distances, f_distance)
    pos = wp
  }

  distances %>% sum()
}

# Part 2
rearrange_program <- function(program, rail) {
  tibble::tibble(wp = program %>% stringr::str_split_1(pattern = "")) %>% 
    dplyr::left_join(rail[-1, ], by = "wp") %>% 
    dplyr::arrange(-idx) %>% 
    dplyr::pull(wp) %>% 
    stringr::str_c(collapse = "")
}

# Load data
program <- readr::read_lines("data/day_02.txt")
rail <- tibble::tibble(wp = c("r", "o", "y", "g", "b", "v", "r"), idx = 0:(length(wp) - 1))

# Solution 1
program_distance(program, rail)

# Solution 2
rearrange_program(program, rail) %>% program_distance(rail)








2





