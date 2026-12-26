# Last checks on the 1860s trial: separate known groups, reprinted text, and the Tocqueville group.
# Run from the project root after trial.R and extra.R. Prints aggregates only.
source("diversity/common.R")
options(width = 170)
base <- "exports/diversity-20261222"
out <- "data/diversity_20261222"
classical <- c("athens", "athenian", "athenians", "sparta", "spartan", "solon", "pericles", "greek", "greece")
party <- c("party", "parties", "convention", "candidate", "vote", "votes", "platform", "election", "congress", "president",
           "douglas")
g <- read.csv(file.path(out, "groups.csv"))
w <- strsplit(g$words, " ")
g$classical <- sapply(w, function(v) sum(v %in% classical))
g$party <- sapply(w, function(v) sum(v %in% party))
ok <- sapply(split(g, list(g$reader, g$k), drop = TRUE), function(d)
  any(outer(d$classical >= 2, d$party >= 4) & !diag(nrow(d))))
z <- do.call(rbind, strsplit(names(ok), ".", fixed = TRUE))
cat("Separate classical and party groups, by reader and number of groups:\n")
print(tapply(ok, list(z[, 1], as.integer(z[, 2])), any))
cat("\nMost classical group at 8 groups:\n")
for (k in unique(g$reader)) {
  d <- g[g$reader == k & g$k == 8, ]
  print(d[which.max(d$classical), c("reader", "pages", "records", "classical", "words")], row.names = FALSE, right = FALSE)
}

p <- readRDS(file.path(base, "results/1860-pages.rds"))
t <- readRDS(file.path(base, "trial.rds"))
core <- readRDS(file.path(base, "core.rds"))$core
x <- p$counts[t$use, ]
bib <- p$pages$bib[t$use]
u <- as(Diagonal(x = 1 / sqrt(rowSums(x^2))) %*% x[, colSums(x > 0) <= .2 * nrow(x)], "CsparseMatrix")
u <- as(Diagonal(x = 1 / pmax(sqrt(rowSums(u^2)), 1e-12)) %*% u, "CsparseMatrix")
s <- as.matrix(tcrossprod(u))
diag(s) <- 0
copy <- igraph::graph_from_adjacency_matrix(s > .8, mode = "undirected")
m <- igraph::components(copy)$membership
first <- !duplicated(m)
cat("\nPages nearly identical to another page (cosine over .8 on less common words):", sum(rowSums(s > .8) > 0),
    "; with another record:", sum(sapply(seq_along(bib), function(i) any(s[i, ] > .8 & bib != bib[i]))),
    "; pages left after keeping one of each:", sum(first), "\n")
cat("Pages with a near copy, by core group:\n")
print(round(tapply(rowSums(s > .8) > 0, core, mean), 2))

cat("\nWith one page per near-copy family: agreement of new 6-group clusters with the old, and between readers\n")
new <- sapply(t$score, function(v) groups_of(v[first, ], 6)$cluster)
print(round(sapply(colnames(new), function(k) ari(new[, k], t$fit[[k]][["6"]][first])), 2))
print(round(sapply(colnames(new), function(a) sapply(colnames(new), function(b) ari(new[, a], new[, b]))), 2))

ads <- c("vols", "cloth", "edition", "8vo", "12mo", "crown", "price", "author", "translated")
rate <- function(i, v) round(mean(rowSums(x[i, colnames(x) %in% v, drop = FALSE] > 0) >= 2), 2)
size <- rowSums(x)
cat("\nShare of pages with two or more bookseller's words, and share naming Tocqueville, by core group:\n")
print(data.frame(group = 1:6, pages = as.integer(table(core)), ads = sapply(1:6, function(k) rate(which(core == k), ads)),
  tocqueville = sapply(1:6, function(k) round(mean(rowSums(x[which(core == k), "tocqueville", drop = FALSE]) > 0), 2)),
  athens = sapply(1:6, function(k) round(mean(rowSums(x[which(core == k), c("athens", "athenian", "athenians"), drop = FALSE] > 0) > 0), 2))),
  row.names = FALSE)
