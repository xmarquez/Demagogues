# Exploratory comparison of existing confirmation clusters and v2 coefficients.
# Run at project root with Rscript --vanilla confirm/diversity.R.
# No new clusters or classifiers are fitted. Group numbers are local to each fit.
cluster_dir <- "data/confirm_20261220"
model_dir <- "data/v2_20261220"
groups <- read.csv(file.path(cluster_dir, "groups.csv"))
design <- read.csv(file.path(cluster_dir, "by_decade.csv"))
stability <- read.csv(file.path(cluster_dir, "stability.csv"))
metrics <- read.csv(file.path(model_dir, "metrics.csv"))
years <- sort(design$year[design$n == 3000])
key <- c("year", "mode", "k")
groups <- subset(groups, year %in% years)
stopifnot(length(years) == 10, !anyDuplicated(groups[c(key, "group")]))
parts <- split(groups, groups[key], drop = TRUE)
result <- do.call(rbind, lapply(parts, function(g) {
  n <- sum(g$held)
  stopifnot(nrow(g) == g$k[1], n > 1, all(g$held >= 0))
  p <- g$held[g$held > 0] / n
  h <- -sum(p * log2(p))
  data.frame(g[1, key], n = n, bits = h, effective_groups = 2^h,
             different_pair = 1 - sum(g$held * (g$held - 1)) / (n * (n - 1)))
}))
result <- merge(result, stability[c(key, "training", "heldout", "ari")], by = key)
stopifnot(nrow(result) == 100, all(result$n == result$heldout),
          all(result$effective_groups <= result$k + 1e-9),
          all(result$different_pair >= 0 & result$different_pair <= 1))
write.csv(result, file.path(cluster_dir, "diversity.csv"), row.names = FALSE)
# Equal weight for each of the ten sampled decades. The split is exploratory.
for (omit in list(NULL, 1860)) {
  s <- subset(result, !year %in% omit)
  print(aggregate(effective_groups ~ mode + k + I(year >= 1940), s, mean))
}
print(subset(result, mode == "filtered" & k == 5))
print(aggregate(selected ~ year, subset(metrics, engine == "xgboost"), range))
linear <- subset(metrics, primary & cap == 3000 & engine == "elastic")
stopifnot(nrow(linear) == 19 * 2 * 5, all(is.finite(linear$entropy_bits)))
w <- aggregate(entropy_bits ~ year + mask, linear, mean)
print(aggregate(entropy_bits ~ mask + I(year >= 1940), subset(w, year %in% years), mean))
support <- read.csv(file.path(model_dir, "support.csv"))
adjective <- subset(support, engine == "elastic" & !mask & year %in% years & word == "democratic")
stopifnot(nrow(adjective) == length(years), all(adjective$draws == 5))
print(aggregate(mass ~ I(year >= 1940), adjective, mean))

png(file.path(cluster_dir, "diversity.png"), width = 1560, height = 1040, res = 150,
    bg = "#FFFEFA")
ink <- "#183748"
teal <- "#00746B"
rust <- "#AC441E"
par(mfrow = c(2, 1), mar = c(2, 4, 3.7, 1.5), oma = c(1.7, 0, 0, 0),
    col.axis = ink, col.main = ink, col = ink, fg = ink, family = "sans")
plot(NA, xlim = c(1830, 2010), ylim = c(7, 10), axes = FALSE, xlab = "", ylab = "")
title("How widely is predictive weight spread across words?", adj = 0, line = 2.1)
mtext("Shannon entropy in bits, averaged across five elastic-net fits per decade", adj = 0, line = .55)
abline(h = 7:10, col = "#DBE2DF")
axis(2, at = 7:10, las = 1, tick = FALSE)
axis(1, at = seq(1840, 2000, 20), tick = FALSE, line = -.5)
for (masked in c(TRUE, FALSE)) {
  d <- subset(w, mask == masked)
  lines(d$year, d$entropy_bits, type = "o", pch = if (masked) 17 else 16,
        lwd = 2, col = if (masked) teal else rust)
}
legend("bottomleft", "Remove democracy", col = rust, pch = 16, lwd = 2, bty = "n", cex = .87)
legend("bottom", "Remove democra*", col = teal, pch = 17, lwd = 2, bty = "n", cex = .87)
plot(NA, xlim = c(1830, 2010), ylim = c(3.95, 5.05), axes = FALSE, xlab = "", ylab = "")
title("How evenly are books divided among five groups?", adj = 0, line = 2.1)
mtext("Effective groups among held-out books. Five means equal shares. Each decade has its own groups.", adj = 0, line = .55, cex = .92)
abline(h = seq(4, 5, .25), col = "#DBE2DF")
axis(2, at = seq(4, 5, .25), las = 1, tick = FALSE)
axis(1, at = years, tick = FALSE, line = -.5, cex.axis = .9)
d <- subset(result, k == 5 & mode == "filtered")
u <- subset(result, k == 5 & mode == "original")
stopifnot(identical(d$year, u$year))
segments(d$year, d$effective_groups, u$year, u$effective_groups, col = "#687D84", lwd = 2)
points(d$year, d$effective_groups, pch = 16, cex = 1.15, col = ink)
points(u$year, u$effective_groups, pch = 1, cex = 1.4, col = ink, lwd = 1.4)
legend("bottomright", c("Publishing terms filtered", "Publishing terms retained"), col = ink,
       pch = c(16, 1), bty = "n", cex = .89)
mtext("Both panels use a 3,000-volume training cap. The lower panel uses the earlier confirmation sample and removes democra*.",
      side = 1, outer = TRUE, line = .35, cex = .77, col = ink)
invisible(dev.off())
