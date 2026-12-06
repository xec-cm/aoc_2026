library(magrittr)

parse_wires <- function(lines) {
  tibble::tibble(line = lines) %>% 
    tidyr::separate_wider_delim(line, "-", names = c("from", "to")) %>% 
    tidyr::separate_longer_delim(to, ",") %>% 
    dplyr::mutate(dplyr::across(c(from, to), as.integer)) %>% 
    dplyr::transmute(id1 = pmin(from, to), id2 = pmax(from, to)) %>% 
    dplyr::distinct()
}

find_center <- function(edges, anchors = NULL, target = 2026) {
  graph <- igraph::graph_from_data_frame(edges, directed = FALSE)
  degree <- igraph::degree(graph)
  corners <- names(degree)[degree == 2L]
  d <- igraph::distances(graph, corners)
  width <- sqrt(igraph::vcount(graph)) - 1L

  if (is.null(anchors)) {
    middle <- colSums(d == width) == 4L
    return(as.integer(colnames(d)[middle]))
  }

  adjacent <- which(d[1L, corners] == width)
  local_xy <- t((d[rep(1L, 2L), ] - d[adjacent, ] + width) / 2)
  positions <- local_xy[as.character(c(1:3, target)), , drop = FALSE]

  offsets <- sweep(positions, 2L, positions[1L, ], "-")
  axes <- cbind(offsets, -offsets)
  expected <- sweep(anchors, 2L, anchors[1L, ], "-")

  aligned <- vapply(1:2, function(i) { which(colSums(axes[1:3, ] == expected[, i]) == 3L)}, 1)
  paste(axes[4L, aligned] + anchors[1L, ], collapse = ",")
}

# Solution 1
readr::read_lines("data/day_06.txt") %>% parse_wires() %>% find_center()

# Solution 2
anchors <- rbind(c(47, 30), c(29, 59), c(56, 35))                                
readr::read_lines("data/day_06.txt") %>% parse_wires() %>% find_center(anchors) 
