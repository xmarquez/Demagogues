# Tables, tests and figure for the breadth study, following breadth/protocol.md. Run from the project root.
# Reads the private exports/breadth-20261226/breadth.rds and writes aggregates to data/breadth_20261226/.
suppressPackageStartupMessages(library(ggplot2))
options(width = 180)
out <- "data/breadth_20261226"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
emit <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE)
z <- readRDS("exports/breadth-20261226/breadth.rds")
names(z) <- sapply(z, function(v) paste(v$sample, v$decade))
results <- do.call(rbind, lapply(z, function(v) do.call(rbind, lapply(names(v$checks), function(k) {
  t <- v$checks[[k]]$table
  if (is.null(t)) NULL else data.frame(sample = v$sample, decade = v$decade, check = k, t)
}))))
results <- results[order(results$check != "main", results$check, results$sample, results$noun, results$decade), ]
emit(results, "breadth")
emit(do.call(rbind, lapply(z, function(v) data.frame(sample = v$sample, decade = v$decade, read = v$read, near_copies = v$copies, t(v$attrition)))), "books")

#' Change between two groups of decades, with a resampling interval
#'
#' @param noun,minus Noun to test, and optionally one whose change is subtracted. Resamples are paired within a sample.
change <- function(sample, noun, from, to, check = "main", minus = NULL, measure = "ratio") {
  value <- function(decades) {
    v <- lapply(decades, function(d) {
      r <- z[[paste(sample, d)]]$checks[[check]]
      if (is.null(r)) return(NULL)
      b <- if (measure == "ratio") r$boot_ratio else r$boot
      t <- setNames(r$table[[measure]], r$table$noun)
      s <- function(m) if (is.null(minus)) m[noun] else m[noun] - m[minus]
      c(s(t), b[, noun] - if (is.null(minus)) 0 else b[, minus])
    })
    if (any(vapply(v, is.null, NA))) return(NULL)
    Reduce(`+`, v) / length(v)
  }
  a <- value(from)
  b <- value(to)
  if (is.null(a) || is.null(b)) return(NULL)
  d <- b - a
  data.frame(sample, noun, minus = if (is.null(minus)) "" else minus, check, measure, from = paste(range(from), collapse = "-"),
             to = paste(range(to), collapse = "-"), change = d[1], low = quantile(d[-1], .025), high = quantile(d[-1], .975), row.names = NULL)
}
spans <- list(narrowed = list(1900, 2000), narrowed_avg = list(c(1890, 1900, 1910), c(1980, 1990, 2000)),
              broadened = list(1840, 1900), broadened_avg = list(c(1840, 1850, 1860), c(1890, 1900, 1910)))
checks <- unique(results$check)
tests <- do.call(rbind, lapply(names(spans), function(s) do.call(rbind, lapply(checks, function(k) do.call(rbind, lapply(c("ratio", "concentration"),
  function(m) {
    f <- function(...) change(..., from = spans[[s]][[1]], to = spans[[s]][[2]], check = k, measure = m)
    r <- rbind(f("democracy", "democracy"), f("shared", "democracy"), f("shared", "liberty"), f("shared", "freedom"),
               f("shared", "democracy", minus = "liberty"), f("shared", "democracy", minus = "freedom"))
    if (is.null(r)) NULL else cbind(contrast = s, r)
  }))))))
emit(tests, "tests")

pick <- function(contrast, sample, minus, measure, check = "main") {
  t <- tests[tests$contrast == contrast & tests$sample == sample & tests$noun == "democracy" & tests$minus == minus & tests$measure == measure &
               tests$check == check, ]
  stopifnot(nrow(t) == 1)
  t
}
up <- function(c, s, m) all(sapply(c("ratio", "concentration"), function(k) pick(c, s, m, k)$low > 0))
down <- function(c, s, m) all(sapply(c("ratio", "concentration"), function(k) pick(c, s, m, k)$high < 0))
verdict <- data.frame(claim = c("Narrowed after 1900", "Broadened before 1900"),
  single_decades = c(up("narrowed", "democracy", "") && up("narrowed", "shared", "liberty"), down("broadened", "democracy", "")),
  averages = c(up("narrowed_avg", "democracy", "") && up("narrowed_avg", "shared", "liberty"), down("broadened_avg", "democracy", "")))
verdict$supported <- verdict$single_decades & verdict$averages
emit(verdict, "verdict")

main <- results[results$check == "main", ]
cat("Ratio of similarities, main results\n")
show <- main
show$cell <- sprintf("%.2f (%.2f-%.2f)", show$ratio, show$ratio_low, show$ratio_high)
print(reshape(transform(show, set = paste(sample, noun, sep = "/"))[, c("decade", "set", "cell")], idvar = "decade", timevar = "set", direction = "wide"), row.names = FALSE)
print(main[main$sample == "democracy", c("decade", "books", "similarity", "similarity_other", "concentration", "within", "within_other", "js_concentration")],
      row.names = FALSE, digits = 3)
cat("\nTests\n")
print(tests[tests$check == "main", -c(5)], row.names = FALSE, digits = 3)
cat("\nVerdict by the protocol's rules\n")
print(verdict, row.names = FALSE)
cat("\nIs the sample big enough? Democracy sample: ratio by number of works, and in two halves\n")
size <- results[results$sample == "democracy" & results$check %in% c("first_250", "first_500", "main", "half_odd", "half_even"), ]
size$half_width <- (size$ratio_high - size$ratio_low) / 2
wide <- function(v) tapply(size[[v]], list(size$decade, size$check), mean)[, c("first_250", "first_500", "main", "half_odd", "half_even")]
print(round(wide("ratio"), 3))
cat("Average half-width of the interval:\n")
print(round(colMeans(wide("half_width")), 3))
h <- wide("ratio")
s <- wide("half_width")
cat("Halves differ by more than their joint interval in", sum(abs(h[, "half_odd"] - h[, "half_even"]) > sqrt(s[, "half_odd"]^2 + s[, "half_even"]^2)), "of", nrow(h),
    "decades (about 1 in 20 expected). Correlation of the halves over decades:", round(cor(h[, "half_odd"], h[, "half_even"]), 2), "\n")
cat("\nChecks, change in ratio\n")
k <- tests[tests$check != "main" & tests$measure == "ratio" & tests$contrast %in% c("narrowed_avg", "broadened_avg") & tests$noun == "democracy" &
             tests$minus != "freedom", ]
print(k[, c("contrast", "check", "sample", "minus", "change", "low", "high")], row.names = FALSE, digits = 2)

main$tentative <- main$decade %in% c(1820, 1830, 2010)
main$panel <- ifelse(main$sample == "democracy", "Books with democracy", "Books with all three words")
g <- ggplot(main, aes(decade, ratio, colour = noun, fill = noun)) +
  geom_hline(yintercept = 1, colour = "grey60") + geom_ribbon(aes(ymin = ratio_low, ymax = ratio_high), alpha = .15, colour = NA) +
  geom_line() + geom_point(aes(shape = tentative), size = 1.8, fill = "white") + facet_wrap(~panel) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
  scale_colour_manual(values = c(democracy = "#1b6ca8", liberty = "#c0561f", freedom = "#4b8b3b"), aesthetics = c("colour", "fill")) +
  labs(x = NULL, y = "Similarity compared with other pages\nof the same books", colour = NULL, fill = NULL,
       caption = "Higher means pages are more alike. 1 means as varied as the rest of their books. Open points: few books.") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave(file.path(out, "breadth.png"), g, width = 9, height = 4.8, dpi = 160, bg = "white")
