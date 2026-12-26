# How precise is the similarity ratio with more books? Uses the 1860s settings books only. Run from the project root.
source("breadth/measure.R")
d <- lapply(c("democracy", "shared"), function(s) read_sample(sprintf("exports/breadth-20261226/pages/settings-%s-1860", s)))
w <- weights_from(lapply(d, word_counts), min_books = 4)
sizes <- c(50, 100, 190)
z <- do.call(rbind, lapply(sizes, function(n) do.call(rbind, lapply(1:6, function(i) {
  set.seed(i)
  some <- sample(unique(d[[1]]$rows$book), min(n + 5, 200))
  t <- measure(d[[1]], w, "democracy", books = some, most = n, draws = 5, resamples = 200, seed = i)$table
  data.frame(n, ratio = t$ratio, half = (t$ratio_high - t$ratio_low) / 2)
}))))
s <- aggregate(cbind(ratio, half) ~ n, z, mean)
s$sd_between <- aggregate(ratio ~ n, z, sd)$ratio
print(s, digits = 3)
fit <- lm(log(half) ~ log(n), s)
for (n in c(250, 500, 1000, 2000)) cat(n, "books: interval about +/-", round(exp(predict(fit, data.frame(n = n))), 3),
                                       "; if it shrinks with the square root:", round(s$half[3] * sqrt(190 / n), 3), "\n")
