#' Plot recurring predictors and matched comparisons for the democracy study
#'
#' @param directory Folder with support.csv and adjacent.csv from v2_analyse().
#' @param low Lowest divergence on the axis, which spans .4 bits.
#' @return Path to a PNG summarising five-draw support and disjoint comparisons.
v2_plot <- function(directory, low = .2) {
  support <- read.csv(file.path(directory, "support.csv"))
  pairs <- read.csv(file.path(directory, "adjacent.csv"))
  pairs <- subset(pairs, !mask & !is.na(disjoint))
  years <- seq(1830L, 2010L, 10L)
  words <- c("liberty", "freedom")
  counts <- xtabs(draws ~ word + year + mask,
                  subset(support, engine == "elastic" & year %in% years & word %in% words))
  stopifnot(identical(as.integer(dimnames(counts)$year), years),
            all(counts >= 0 & counts <= 5), nrow(pairs) == 16, all(pairs$cap == 3000))
  file <- file.path(directory, "neighbourhoods.png")
  png(file, width = 1840, height = 1240, res = 160, bg = "#FFFEFA")
  on.exit(dev.off())
  ink <- "#142E40"
  grey <- "#506674"
  teal <- "#016B68"
  copper <- "#A13F1A"
  par(mar = rep(0, 4), xaxs = "i", yaxs = "i", fg = ink, col = ink, family = "sans")
  plot.new()
  plot.window(c(0, 23), c(0, 16))
  text(.65, 15.2, "Which words predict a page containing democracy?", adj = 0, font = 2, cex = 1.55)
  text(.65, 14.42, "Number of training draws in which each word ranks among the 50 strongest positive predictors, out of five.",
       adj = 0, col = grey)
  x <- 3.85 + seq_along(years) * .95
  text(x, 13.48, years, cex = .78, col = grey)
  for (i in 1:4) {
    masked <- i > 2
    w <- if (i %% 2 == 1) 1 else 2
    y <- c(12.7, 11.85, 10.7, 9.85)[i]
    v <- counts[words[w], , as.character(masked)]
    colour <- c(teal, copper)[w]
    ramp <- grDevices::colorRampPalette(c("#EEF0ED", colour))(6)
    text(.65, y, words[w], adj = 0, font = 2, col = colour)
    text(4.07, y, if (masked) "family" else "exact", adj = 1, cex = .78, col = grey)
    rect(x - .45, y - .4, x + .45, y + .4, col = ramp[1 + v], border = NA)
    text(x, y, v, col = ifelse(v >= 4, "white", ink), font = 2, cex = .87)
  }
  text(.65, 8.92, "Exact removes democracy. Family also removes words beginning with democra. The columns show decade starts.",
       adj = 0, col = grey, cex = .88)
  segments(.65, 8.27, 22.35, 8.27, col = "#CFD8D7")
  text(.65, 7.48, "How much does the neighbourhood change?", adj = 0, font = 2, cex = 1.4)
  text(.65, 6.73, "Mean divergence in bits between positive word weights, with the exact word removed. Each column compares two decades.",
       adj = 0, col = grey, cex = .88)
  xx <- seq(2.4, 21.9, length.out = nrow(pairs))
  for (tick in seq(low, low + .4, .1)) {
    y <- 1.93 + (tick - low) * 9
    segments(1.76, y, 22.35, y, col = "#E1E5E2")
    text(1.5, y, sprintf("%.1f", tick), adj = 1, col = grey, cex = .82)
  }
  between <- 1.93 + (pairs$between - low) * 9
  within <- 1.93 + (pairs$disjoint - low) * 9
  segments(xx, within, xx, between, col = "#829394", lwd = 2)
  points(xx, between, pch = 16, col = ink, cex = 1.12)
  points(xx, within, pch = 21, col = ink, bg = "#FFFEFA", lwd = 1.6, cex = 1.02)
  points(c(2.4, 8.2), c(6.06, 6.06), pch = c(16, 21), lwd = 1.6)
  text(c(2.75, 8.55), 6.06, c("Adjacent decades", "Disjoint samples within each decade"), adj = 0, cex = .88)
  text(xx, 1.22, paste(pairs$earlier, pairs$later, sep = "\n"), cex = .78, col = grey)
  text(.65, .34, "English democracy workset   /   Elastic net   /   Up to 3,000 training volumes per draw   /   Jensen-Shannon divergence",
       col = grey, adj = 0, cex = .79)
  file
}
