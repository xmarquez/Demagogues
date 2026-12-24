# Corrected word recurrence, neighbouring-decade comparison and figure for DEMOCRACY_V2.md.
# Usage: Rscript penalty/v2_tables.R, after penalty/fetch.ps1. The original penalties
# must first give back the published tables.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("R/coefficient_stability.R")
source("v2/analysis.R")
source("v2/plot.R")
old <- function(name) read.csv(file.path("data/v2_20261220", paste0(name, ".csv")), fileEncoding = "UTF-8")
out <- "data/corrected_20261222/v2"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
emit <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE,
  fileEncoding = "UTF-8")
read_all <- function(pattern) {
  unlist(lapply(list.files("exports/penalty-20261222/results", pattern, full.names = TRUE), readRDS),
    recursive = FALSE)
}
fits <- Filter(function(f) f$info$alpha == .5, read_all("^democracy-"))
controls <- read_all("^control-")
stopifnot(length(fits) == 320, length(controls) == 170)

build <- function(pick) {
  mass <- lapply(fits, function(f) coefficient_mass(f$beta[[pick]]))
  info <- bind_rows(lapply(fits, "[[", "info"))
  scores <- bind_cols(info[c("year", "draw", "mask")], bind_rows(lapply(fits,
    function(f) f$picks[f$picks$pick == pick, ])))
  support <- bind_rows(lapply(seq_along(mass), function(i) {
    z <- head(mass[[i]], 50)
    data.frame(year = info$year[i], engine = "elastic", mask = info$mask[i], word = names(z), rank = seq_along(z),
      mass = unname(z))
  })) |> group_by(year, engine, mask, word) |>
    summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5, .groups = "drop") |>
    arrange(year, engine, mask, desc(draws), median_rank, word)
  ref <- lapply(split(controls, vapply(controls, function(f) f$info$year, integer(1))), function(z) {
    v2_reference(lapply(z[order(vapply(z, function(f) f$info$draw, integer(1)))], function(f) f$beta[[pick]]))
  })
  at <- function(y) mass[info$year == y & !info$mask][order(info$draw[info$year == y & !info$mask])]
  adjacent <- bind_rows(lapply(seq(1850L, 2000L, 10L), function(y) {
    between <- v2_pairs(at(y), at(y + 10L))
    ends <- c(v2_pairs(at(y)), v2_pairs(at(y + 10L)))
    disjoint <- mean(unlist(ref[as.character(c(y, y + 10L))]))
    data.frame(earlier = y, later = y + 10L, cap = 3000L, mask = FALSE, between, within_earlier = ends[1],
               within_later = ends[2], excess = between - mean(ends), disjoint, excess_disjoint = between - disjoint)
  }))
  disjoint <- bind_rows(lapply(names(ref), function(k) data.frame(year = as.integer(k), pair = 1:5, js = ref[[k]])))
  list(scores = scores, support = support, adjacent = adjacent, disjoint = disjoint)
}
same <- function(new, old, what) {
  check <- all.equal(as.data.frame(new), as.data.frame(old), tolerance = 1e-6, check.attributes = FALSE)
  if (!isTRUE(check)) stop(what, ": ", paste(check, collapse = "; "))
  cat("Published", what, "reproduced:", nrow(old), "rows\n")
}
first <- build("original")
# The published v2 table stores old letters as text such as <U+017F>
escape <- function(w) {
  vapply(w, function(s) {
    k <- utf8ToInt(s)
    paste(ifelse(k > 127, sprintf("<U+%04X>", k), strsplit(s, "")[[1]]), collapse = "")
  }, character(1), USE.NAMES = FALSE)
}
key <- function(x) arrange(mutate(x, word = escape(word)), year, mask, word)
same(key(first$support), key(filter(old("support"), engine == "elastic")), "word recurrence")
published <- old("adjacent") |> filter(!mask, !is.na(disjoint))
same(first$adjacent, published[names(first$adjacent)], "neighbouring decades")
same(arrange(first$disjoint, year, pair), arrange(old("disjoint"), year, pair), "disjoint pairs")
second <- build("extended")
emit(second$scores, "scores")
emit(second$support, "support")
emit(second$adjacent, "adjacent")
emit(second$disjoint, "disjoint")
# The figure needs a row for every decade, including those where neither word is listed
plot_dir <- file.path(tempdir(), "v2_figure")
dir.create(plot_dir)
zeros <- expand.grid(year = seq(1830L, 2010L, 10L), engine = "elastic", mask = c(FALSE, TRUE),
                     word = c("liberty", "freedom"), draws = 0L, stringsAsFactors = FALSE)
write.csv(bind_rows(second$support, zeros), file.path(plot_dir, "support.csv"), row.names = FALSE)
write.csv(second$adjacent, file.path(plot_dir, "adjacent.csv"), row.names = FALSE)
stopifnot(file.copy(v2_plot(plot_dir, low = .3), file.path(out, "neighbourhoods.png"), overwrite = TRUE))
cat("Wrote", out, "\n")
