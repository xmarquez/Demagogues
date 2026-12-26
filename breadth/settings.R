# Choose settings on the 1860s settings books only. Run from the project root.
source("breadth/measure.R")
options(width = 160)
base <- "exports/breadth-20261226/pages/settings-%s-1860"
d <- lapply(c(democracy = "democracy", shared = "shared"), function(s) read_sample(sprintf(base, s)))
w <- weights_from(lapply(d, word_counts), min_books = 4)
cat("Vocabulary:", length(w), "words. Left out as widespread: 150\n")
for (s in names(d)) {
  z <- d[[s]]
  need <- if (s == "shared") kinds else kinds[c(1, 4)]
  size <- rowSums(z$x[, intersect(colnames(z$x), names(w))])
  cat("\n", s, ": books", nrow(z$books), "\n")
  cat("  with a word page before / after the length rule:", sapply(need, function(k) paste0(k, " ", sum(z$books[[paste0("before_", k)]] > 0),
      "/", sum(z$books[[paste0("after_", k)]] > 0))), "\n")
  for (n in c(50, 80)) cat("  books with every kind at", n, "vocabulary words:", length(Reduce(intersect, lapply(need, function(k)
    z$rows$book[z$rows[[k]] > 0 & size >= n]))), "\n")
  cat("  vocabulary words per page:", quantile(size, c(.05, .25, .5, .75)), "\n")
  cat("  near copies dropped:", length(near_copies(z$x[, names(w)[names(w) %in% colnames(z$x)]], z$rows$book, w[names(w) %in% colnames(z$x)])), "\n")
}
cat("\nHow much the answer moves with the random draws (three seeds), by number of draws:\n")
time <- system.time(for (n in c(5, 20)) {
  v <- sapply(1:3, function(i) measure(d$democracy, w, "democracy", draws = n, resamples = 200, seed = i)$table[, c("concentration", "low", "high")])
  cat(n, "draws: spread", round(diff(range(unlist(v[1, ]))), 4), "; width of the interval", round(mean(unlist(v[3, ]) - unlist(v[2, ])), 4), "\n")
})
cat("Seconds:", round(time[3]), "\n")
