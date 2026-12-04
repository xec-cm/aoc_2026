library(magrittr)

# Part 1
min_instructions <- function(barcode) {
  colors <- stringr::str_split(barcode, pattern = "", simplify = TRUE)
  known <- which(colors != "?")

  if (length(known) < 2) return(1L)
  for (k in seq_along(colors)) {
    groups <- split(colors[known], (known - 1L) %% k)
    matches <- vapply(groups, function(group) { length(unique(group)) == 1L }, logical(1))
    if (all(matches)) return(k)
  }
}

# Load data
barcodes <- readr::read_lines("data/day_04.txt")

# Solution 1
vapply(barcodes, min_instructions, integer(1)) %>% sum()

# Solution 2
barcodes %>% stringr::str_c(collapse = "") %>% min_instructions() %>% sum()
