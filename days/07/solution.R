library(magrittr)

# Part 1 and 2
parse_instructions <- function(lines) {
  ids <- stringr::str_extract_all(lines, "[A-Z]+")
  numbers <- stringr::str_extract_all(lines, "[+-]?[0-9]+")
  positions <- sort(unique(unlist(ids))) 

  A <- matrix( 0, nrow = length(lines), ncol = length(positions), dimnames = list(NULL, positions))
  B <- matrix(0, nrow = length(lines), ncol = 2L, dimnames = list(NULL, c("x", "y")))
  coefficients <- list(1, c(1, -1), c(2, -1, -1))

  for (i in seq_along(lines)) {
    terms <- ids[[i]]
    weights <- tapply(coefficients[[length(terms)]], terms, sum)
    A[i, names(weights)] <- weights
    if (length(numbers[[i]]) > 0L) { B[i, ] <- as.numeric(numbers[[i]])}
  }

  list(A = A, B = B)
}

resolve_position <- function(A, B, id) {
  target <- as.numeric(colnames(A) == id)
  weights <- t(A) %>% qr() %>% qr.coef(target)
  weights[is.na(weights)] <- 0
  weights %>% crossprod(., B) %>% drop()
}

# Load data
lines <- readr::read_lines("data/day_07.txt")

# Part 1
lines %>% parse_instructions() %>% { resolve_position(.[["A"]], .[["B"]], id = "SHOVEL") }

# Part 2
lines %>% parse_instructions() %>% { resolve_position(.[["A"]], .[["B"]], id = "X") }