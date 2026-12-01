# Run from the repository root with Rscript scripts/make_winter_banner.R.

make_winter_banner <- function(output = "assets/winter-lights.gif") {
  if (!requireNamespace("gifski", quietly = TRUE)) {
    stop('Install gifski with install.packages("gifski").', call. = FALSE)
  }

  width <- 720L
  height <- 172L
  n_frames <- 24L
  set.seed(2026)
  stars <- data.frame(x = sample(180, 34), y = sample(15:42, 34, replace = TRUE))
  snow <- data.frame(x = runif(30, 0, 180), y = runif(30, 0, 40), phase = runif(30, 0, 2 * pi))
  lights <- data.frame(x = c(87, 94, 83, 91, 97, 80, 87, 94, 100),
                       y = c(23, 22, 16, 17, 15, 11, 12, 10, 11))
  palette <- c("#FCE490", "#F8AA9C", "#7CDDCA", "#FFF1BC")

  pine <- function(x, y, size, shadow, highlight) {
    for (level in 0:2) {
      bottom <- y + size * (0.25 - level * 0.125)
      top <- y + size * (1 - level * 0.25)
      half <- size * (0.19 + level * 0.135)
      polygon(c(x - half, x, x + half), c(bottom, top, bottom), col = shadow, border = NA)
      polygon(c(x - half, x, x), c(bottom, top, bottom + 1), col = highlight, border = NA)
    }
  }

  draw_frame <- function(file, frame) {
    png(file, width = width, height = height)
    on.exit(dev.off())
    par(mar = rep(0, 4), xaxs = "i", yaxs = "i")
    plot.new()
    plot.window(xlim = c(0, 180), ylim = c(0, 43))
    sky <- colorRampPalette(c("#253A56", "#0E1930"))(43)
    rect(0, 0:42, 180, 1:43, col = sky, border = NA)
    rect(stars$x, stars$y, stars$x + 0.45, stars$y + 0.45, col = "#8DA9C1", border = NA)

    for (x in c(9, 26, 49, 130, 151, 173)) {
      pine(x, 5, if (x %in% c(26, 151)) 24 else 18, "#19443F", "#225750")
    }
    hills <- c(0, 27, 55, 87, 121, 147, 180)
    polygon(c(hills, 180, 0), c(8, 9, 6, 8, 7, 10, 7, 0, 0), col = "#9DB9CA", border = NA)
    polygon(c(hills, 180, 0), c(4, 6, 4, 6, 4, 7, 4, 0, 0), col = "#D2E3E9", border = NA)
    rect(88, 5, 92, 12, col = "#8A624B", border = NA)
    pine(90, 8, 27, "#11644D", "#248167")
    lines(c(86, 90, 94), c(24, 22, 23), col = "#B99045", lwd = 2)
    lines(c(81, 88, 98), c(18, 15, 17), col = "#B99045", lwd = 2)
    lines(c(78, 86, 101), c(12, 9, 11), col = "#B99045", lwd = 2)
    polygon(c(90, 92.3, 90, 87.7), c(38, 35.5, 33, 35.5), col = "#FCE490", border = NA)

    colors <- palette[(seq_len(nrow(lights)) + frame %/% 6L - 1L) %% length(palette) + 1L]
    rect(lights$x, lights$y, lights$x + 0.8, lights$y + 0.8, col = colors, border = NA)
    x <- (snow$x + 2 * sin(snow$phase + 2 * pi * frame / n_frames)) %% 180
    y <- (snow$y - frame * 40 / n_frames) %% 40
    rect(x, y, x + 0.65, y + 0.65, col = "#EEF6FA", border = NA)
  }

  frame_dir <- tempfile("winter-banner-")
  dir.create(frame_dir)
  on.exit(unlink(frame_dir, recursive = TRUE))
  files <- file.path(frame_dir, sprintf("frame-%02d.png", 0:(n_frames - 1L)))
  for (i in seq_along(files)) draw_frame(files[i], i - 1L)

  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  gifski::gifski(files, gif_file = output, width = width, height = height,
                 delay = 0.12, loop = TRUE, progress = FALSE)
  invisible(output)
}

if (sys.nframe() == 0L) make_winter_banner()
