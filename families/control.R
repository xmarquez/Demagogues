# Does the refit code, with nothing extra hidden, give the published numbers? Usage: Rscript --vanilla families/control.R BATCH
ok <- TRUE
same <- function(what, a, b) {
  good <- isTRUE(all.equal(a, b, tolerance = 1e-8, check.attributes = FALSE))
  if (!good) print(all.equal(a, b, tolerance = 1e-8))
  cat(if (good) "same     " else "DIFFERENT", what, "\n")
  ok <<- ok && good
}
for (item in readLines(file.path("state", commandArgs(TRUE)[1], "items"))) for (i in 1:5) {
  term <- sub("-.*", "", item)
  j <- (as.integer(sub(".*-", "", item)) - 1700) %/% 10 * 5 + i - 1
  old <- function(kind) readRDS(if (term == "democracy") sprintf("v4root/results/%s-%03d.rds", kind, j) else
    sprintf("v5root/results/%s/%s-%d.rds", item, kind, i))
  long <- readRDS(paste0("../penalty-check-20261222/results/", if (term == "democracy") sprintf("democracy-%03d", j) else
    sprintf("concepts-%s-%d", item, i), ".rds"))[[1]]
  a <- readRDS(sprintf("results/%s/linear-control-%d.rds", item, i))
  b <- old("linear")
  k <- c("ap", "roc", "f1", "loss", "cutoff")
  best <- long$picks[long$picks$pick == "extended", k]
  pick <- function(x, tag) x$metrics[x$metrics$tag == tag, k]
  same(paste(item, i, "SVM, Bayes and elastic net"),
       list(pick(a, "svm"), pick(a, "bayes"), a$weights[c("svm", "bayes")], pick(a, "elastic"), a$weights$elastic),
       list(pick(b, "svm"), pick(b, "bayes"), b$weights[c("svm", "bayes")], best, long$beta$extended))
  a <- readRDS(sprintf("results/%s/tree-control-%d.rds", item, i))
  b <- old("tree")
  same(paste(item, i, "XGBoost"), list(pick(a, "tree"), a$weights$tree), list(pick(b, "tree"), b$weights$tree))
}
cat(if (ok) "PASSED" else "FAILED", "\n")
quit(status = !ok)
