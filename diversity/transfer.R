# Transfer test for the 1860s trial: form groups with half of the vocabulary, then train a
# reader on one group with the other half and test it on another. See diversity/protocol.md.
# Run from the project root after trial.R and extra.R, with the project library (LiblineaR).
source("diversity/common.R")
source("R/dfm_functions.R")
options(width = 170)
year <- 1860
base <- "exports/diversity-20261222"
out <- "data/diversity_20261222"
readers <- c("elastic", "svm", "bayes", "tree")
p <- readRDS(file.path(base, sprintf("results/%s-pages.rds", year)))
b <- readRDS(file.path(base, sprintf("results/%s-background.rds", year)))
core <- readRDS(file.path(base, "core.rds"))
fits <- lapply(list.files(file.path(base, "results"), sprintf("^%s-(tree|linear)-[1-5][.]rds$", year), full.names = TRUE), readRDS)
use <- core$use
share_of <- function(k) {
  f <- Filter(function(z) k %in% names(z$readers), fits)
  evidence_shares(average_evidence(lapply(f, function(z) list(pages = z$pages, evidence = z$readers[[k]]$evidence)),
                                   nrow(p$pages)))$share[use, ]
}
shares <- lapply(setNames(readers, readers), share_of)
tf <- p$counts[use, ]
df <- colSums(tf > 0)
tf <- tf[, df >= 10]
tf@x <- 1 + log(tf@x)
topic <- as(tf %*% Diagonal(x = log(length(use) / df[df >= 10])), "CsparseMatrix")
colnames(topic) <- colnames(tf)
shares$topic <- evidence_shares(topic)$share

# One count matrix: democracy pages first, then pages without it. Folds keep records together.
words <- intersect(colnames(p$counts), colnames(b$counts))
x <- rbind(p$counts[use, words], b$counts[, words])
yes <- seq_len(nrow(x)) <= length(use)
record <- c(p$pages$bib[use], b$pages$bib)
auc <- function(pos, neg) {
  r <- rank(c(pos, neg))
  (sum(r[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) / length(pos) / length(neg)
}
half <- function(s, v) {
  s <- s[, colnames(s) %in% v]
  names <- colnames(s)
  s <- as(Diagonal(x = 1 / pmax(rowSums(s), 1e-12)) %*% s, "CsparseMatrix")
  colnames(s) <- names
  s
}

#' Run one vocabulary split and one fold for every way of forming groups
#'
#' @param i Row of `jobs`.
#' @param size Democracy pages used to train every reader, so that all are equal.
#' @return Data frame of ROC AUC by grouping, tested group and training source.
one_job <- function(i, size = 80L) {
  s <- jobs$split[i]
  a <- core$halves[[s]]
  set.seed(100 * s)
  u <- unique(record)
  test <- setNames(sample(rep(1:3, length.out = length(u))), u)[record] == jobs$fold[i]
  other <- setdiff(words, a)
  freq <- colSums(x[!test, other])
  v <- names(head(sort(freq[freq > 0], decreasing = TRUE), 20000))
  z <- as(dfm_ppmi_worker(x[, v], freq[v] / sum(freq[v]), sum(freq[v])), "dgCMatrix")
  z <- as(Diagonal(x = 1 / pmax(sqrt(rowSums(z^2)), 1e-12)) %*% z, "CsparseMatrix")
  neg <- which(!yes & !test)
  held <- which(!yes & test)
  score <- function(pos) {
    rows <- c(pos, neg)
    m <- LiblineaR::LiblineaR(as(z[rows, ], "RsparseMatrix"), factor(rows %in% pos, levels = c(TRUE, FALSE)), type = 1, cost = .1,
                              bias = 1, epsilon = .01, wi = c(`TRUE` = length(neg) / length(pos), `FALSE` = 1))
    as.numeric(z %*% head(as.numeric(m$W), -1)) * if (as.character(m$ClassNames[1]) == "TRUE") 1 else -1
  }
  do.call(rbind, lapply(names(shares), function(k) {
    g <- groups_of(hellinger_pca(half(shares[[k]], a)), 6, starts = 10)$cluster
    set.seed(1000 * s + jobs$fold[i])
    pick <- function(pool) if (length(pool) > size) sample(pool, size) else pool
    keep <- which(sapply(1:6, function(j) sum(g == j & !test[seq_along(use)]) >= size & sum(g == j & test[seq_along(use)]) >= 20))
    if (length(keep) < 2) return(NULL)
    models <- lapply(keep, function(j) score(pick(which(g == j & !test[seq_along(use)]))))
    random <- lapply(1:3, function(r) score(pick(which(!test[seq_along(use)]))))
    do.call(rbind, lapply(seq_along(keep), function(j) {
      pos <- which(g == keep[j] & test[seq_along(use)])
      one <- function(m) auc(m[pos], m[held])
      data.frame(grouping = k, split = s, fold = jobs$fold[i], group = keep[j], pages = length(pos), own = one(models[[j]]),
                 other = mean(sapply(models[-j], one)), random = mean(sapply(random, one)))
    }))
  }))
}
jobs <- expand.grid(split = 1:3, fold = 1:3)
cl <- parallel::makeCluster(4)
invisible(parallel::clusterEvalQ(cl, {
  source("diversity/common.R")
  source("R/dfm_functions.R")
}))
parallel::clusterExport(cl, c("jobs", "core", "x", "yes", "record", "words", "shares", "use", "auc", "half"))
r <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(nrow(jobs)), one_job))
parallel::stopCluster(cl)
r$lost_other <- r$own - r$other
r$lost_random <- r$own - r$random
write.csv(r, file.path(out, "transfer.csv"), row.names = FALSE)
by_run <- aggregate(cbind(own, other, random, lost_other, lost_random) ~ grouping + split, r, mean)
s <- aggregate(cbind(own, other, random, lost_other, lost_random) ~ grouping, by_run, mean)
s$groups_tested <- as.vector(table(r$grouping)[s$grouping])
s$other_worse_than_random <- tapply(r$other < r$random, r$grouping, mean)[s$grouping]
cat("ROC AUC for a group's held-out pages, by what the reader was trained on (80 democracy pages each):\n")
print(s, digits = 3, row.names = FALSE)
cat("\nBy vocabulary split:\n")
print(by_run, digits = 3, row.names = FALSE)
