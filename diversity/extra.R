# Checks added after the first look at the 1860s trial, plus core groups and held-back pages.
# Run from the project root after diversity/trial.R. See the last section of diversity/protocol.md.
source("diversity/common.R")
options(width = 170)
year <- 1860
base <- "exports/diversity-20261222"
out <- "data/diversity_20261222"
emit <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
readers <- c("elastic", "svm", "bayes", "tree")
p <- readRDS(file.path(base, sprintf("results/%s-pages.rds", year)))
t <- readRDS(file.path(base, "trial.rds"))
fits <- lapply(list.files(file.path(base, "results"), sprintf("^%s-(tree|linear)-[1-5][.]rds$", year), full.names = TRUE), readRDS)
n <- nrow(p$pages)
shares <- lapply(setNames(readers, readers), function(k) {
  f <- Filter(function(z) k %in% names(z$readers), fits)
  evidence_shares(average_evidence(lapply(f, function(z) list(pages = z$pages, evidence = z$readers[[k]]$evidence)), n))$share
})
use <- t$use
record <- p$pages$bib[use]
tf <- p$counts
tf@x <- 1 + log(tf@x)
as_topic <- function(words) {
  df <- colSums(p$counts[use, words] > 0)
  keep <- words[df >= 10]
  m <- as(tf[, keep] %*% Diagonal(x = log(length(use) / df[df >= 10])), "CsparseMatrix")
  colnames(m) <- keep
  evidence_shares(m)$share
}

# 1. How reliable are distances? Split the vocabulary in two and compare the halves.
set.seed(31)
words <- colnames(p$counts)
halves <- replicate(3, sample(words, length(words) %/% 2), simplify = FALSE)
part <- function(s, v) {
  s <- s[, colnames(s) %in% v]
  k <- rowSums(s)
  m <- as(Diagonal(x = 1 / pmax(k, 1e-12)) %*% s, "CsparseMatrix")
  colnames(m) <- colnames(s)
  m
}
half_scores <- function(s, a) list(hellinger_pca(part(s, a)[use, ]), hellinger_pca(part(s, setdiff(words, a))[use, ]))
sets <- c(shares, list(topic = as_topic(words)))
split_scores <- lapply(halves, function(a) lapply(sets, half_scores, a = a))
rel <- sapply(names(sets), function(k) mean(sapply(split_scores, function(z) distance_agreement(z[[k]][[1]], z[[k]][[2]], record))))
cross <- sapply(names(sets), function(a) sapply(names(sets), function(b) mean(sapply(split_scores, function(z)
  distance_agreement(z[[a]][[1]], z[[b]][[2]], record)))))
cat("Distances from one half of the words against the other half (diagonal: same method):\n")
print(cross, digits = 2)
emit(data.frame(set = rownames(cross), cross), "split_vocabulary")

# 2. Do readers agree only because they see the same democracy-related words on the page?
#    Give the words any reader uses equal weight on every page.
strength <- Reduce(`+`, lapply(shares, function(s) {
  v <- setNames(numeric(length(words)), words)
  v[colnames(s)] <- colSums(s[use, ])
  v
}))
vocab <- names(head(sort(strength, decreasing = TRUE), 1000))
flat <- p$counts[, vocab]
flat@x[] <- 1
flat <- evidence_shares(flat)$share
score <- c(t$score, list(same_words = hellinger_pca(flat[use, ])))
cat("\nAgreement with pages described by the 1,000 strongest evidence words, equally weighted:\n")
same <- sapply(names(score), function(k) distance_agreement(score[[k]], score$same_words, record))
print(same, digits = 2)
# The same comparisons on direction only, so a page with one dominant word isn't simply far from everything.
unit <- function(m) m / sqrt(rowSums(m^2))
direction <- sapply(names(score), function(a) sapply(names(score), function(b) distance_agreement(unit(score[[a]]), unit(score[[b]]), record)))
cat("\nRank correlation of distances, direction only:\n")
print(direction, digits = 2)
emit(data.frame(set = rownames(direction), direction), "distance_agreement_direction")

# 3. A stricter "no groups" yardstick that keeps each component's own skewed distribution.
strict <- do.call(rbind, lapply(names(t$score), function(k) do.call(rbind, lapply(c(4, 6, 8), function(j) {
  s <- t$score[[k]]
  null <- sapply(1:5, function(i) {
    set.seed(i)
    tightness(groups_of(apply(s, 2, sample), j, starts = 10))
  })
  data.frame(reader = k, k = j, observed = tightness(groups_of(s, j)), shuffled = mean(null), lowest = min(null))
}))))
cat("\nTightness against shuffled components:\n")
print(strict, row.names = FALSE, digits = 3)
emit(strict, "checks_shuffled")

# 4. Core groups: match each reader's six groups to XGBoost's, the most stable, by shared pages.
permutations <- function(v) if (length(v) == 1) list(v) else unlist(lapply(seq_along(v), function(i)
  lapply(permutations(v[-i]), function(r) c(v[i], r))), recursive = FALSE)
perms <- do.call(rbind, permutations(1:6))
g <- sapply(readers, function(k) t$fit[[k]][["6"]])
align <- function(ref, x) {
  tab <- unclass(table(factor(x, 1:6), factor(ref, 1:6)))
  best <- perms[which.max(apply(perms, 1, function(q) sum(tab[cbind(1:6, q)]))), ]
  best[x]
}
matched <- sapply(readers, function(k) align(g[, "tree"], g[, k]))
votes <- t(apply(matched, 1, tabulate, nbins = 6))
core <- ifelse(apply(votes, 1, max) >= 3, max.col(votes, ties.method = "first"), NA)
chance <- mean(replicate(200, {
  z <- apply(matched, 2, sample)
  mean(apply(apply(z, 1, tabulate, nbins = 6), 2, max) >= 3)
}))
cat("\nPages that at least three readers put in matching groups:", round(mean(!is.na(core)), 3), "; by chance:", round(chance, 3),
    "\nAll four:", round(mean(apply(votes, 1, max) == 4), 3), "\n")
mean_share <- Reduce(`+`, lapply(shares, function(s) {
  m <- as(s, "TsparseMatrix")
  sparseMatrix(i = m@i + 1L, j = match(colnames(s), words)[m@j + 1L], x = m@x, dims = c(n, length(words)), dimnames = list(NULL, words))
})) / 4
w <- leading_words(mean_share[use, ][!is.na(core), ], core[!is.na(core)], 14)
core_table <- data.frame(group = names(w), pages = as.integer(table(core)),
  records = as.integer(tapply(record, core, function(v) length(unique(v)))),
  serial_share = NA, words = sapply(w, paste, collapse = " "))
topic_groups <- t$fit$topic[["6"]]
core_table$largest_topic_share <- sapply(as.integer(names(w)), function(k) max(prop.table(table(topic_groups[which(core == k)]))))
core_table$serial_share <- NULL
print(core_table, row.names = FALSE, right = FALSE, digits = 2)
emit(core_table, "core_groups")
cat("Largest topic group overall holds", round(max(prop.table(table(topic_groups))), 2), "of pages\n")

# Do books keep to one usage? Records with two or three core pages.
multi <- split(core[!is.na(core)], record[!is.na(core)])
multi <- multi[lengths(multi) >= 2]
same_group <- mean(sapply(multi, function(v) mean(combn(v, 2, function(z) z[1] == z[2]))))
q <- prop.table(table(core))
cat("\nTwo core pages from one record share a group", round(same_group, 2), "of the time; from any two records", round(sum(q^2), 2), "\n")

# 5. Held-back pages from the test books, projected and assigned to the fixed groups.
held <- which(p$pages$role == "test")
enough <- held[rowSums(sapply(shares, function(s) rowSums(s[held, ] > 0) < 3)) == 0]
both <- c(use, enough)
new <- sapply(readers, function(k) {
  s <- hellinger_pca(shares[[k]][both, ], fit = seq_along(use))
  centers <- rowsum(s[seq_along(use), ], t$fit[[k]][["6"]]) / as.vector(table(t$fit[[k]][["6"]]))
  back <- nearest(s[seq_along(use), ], centers)
  stopifnot(mean(back == t$fit[[k]][["6"]]) > .97)
  nearest(s[-seq_along(use), ], centers)
})
cat("\nHeld-back pages:", length(enough), "of", length(held), "\nAdjusted Rand index between readers on them (training pages above the diagonal):\n")
a <- sapply(readers, function(i) sapply(readers, function(j) ari(new[, i], new[, j])))
b <- sapply(readers, function(i) sapply(readers, function(j) ari(g[, i], g[, j])))
a[upper.tri(a)] <- b[upper.tri(b)]
print(a, digits = 2)
emit(data.frame(reader = readers, a), "held_back_agreement")
saveRDS(list(use = use, core = core, matched = matched, halves = halves), file.path(base, "core.rds"))
