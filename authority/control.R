# Does the new code give the published numbers? Compares one liberty decade, rerun from its frozen design, with v5 and
# with the longer penalty search. Usage, in the project container: Rscript --vanilla authority/control.R liberty-1780
item <- commandArgs(TRUE)[1]
v5 <- "../concept-readers-20261221"
same <- function(what, a, b, tolerance = 1e-8) {
  ok <- isTRUE(all.equal(a, b, tolerance = tolerance, check.attributes = FALSE))
  cat(if (ok) "same     " else "DIFFERENT", what, "\n")
  if (!ok) print(all.equal(a, b, tolerance = tolerance))
  ok
}
lines <- function(root) {
  f <- sort(list.files(file.path(root, "results", item, "results"), "^shard-.*[.]gz$", full.names = TRUE))
  lapply(f, readLines)
}
ok <- same("pages read", lines("."), lines(v5))
suppressPackageStartupMessages(library(Matrix))
for (i in 1:5) {
  read <- function(root, dir, name) readRDS(file.path(root, dir, item, name))
  ok <- c(ok, same(paste("inputs, draw", i), read(".", "checks", paste0(i, ".rds")), read(v5, "checks", paste0(i, ".rds"))))
  new <- read(".", "results", sprintf("linear-%d.rds", i))
  old <- read(v5, "results", sprintf("linear-%d.rds", i))
  long <- readRDS(sprintf("../penalty-check-20261222/results/concepts-%s-%d.rds", item, i))[[1]]
  tree <- read(".", "results", sprintf("tree-%d.rds", i))
  tree_old <- read(v5, "results", sprintf("tree-%d.rds", i))
  best <- long$picks[long$picks$pick == "extended", ]
  elastic <- new$metrics[new$metrics$tag == "elastic", ]
  shared <- c("cal_ap", "ap", "roc", "f1", "loss", "brier", "cutoff")
  ok <- c(ok, same(paste("  SVM and Bayes, draw", i), list(new$metrics[new$metrics$tag != "elastic", ], new$weights[c("svm", "bayes")]),
                   list(old$metrics[old$metrics$tag != "elastic", ], old$weights[c("svm", "bayes")])),
          same(paste("  first elastic net, draw", i), list(new$first$metrics$ap, new$first$weights),
               list(old$metrics$ap[old$metrics$tag == "elastic"], old$weights$elastic)),
          same(paste("  longer elastic net, draw", i), list(elastic[shared], new$weights$elastic), list(best[shared], long$beta$extended)),
          same(paste("  XGBoost, draw", i), list(tree$metrics, tree$weights), list(tree_old$metrics, tree_old$weights)))
}
cat(if (all(ok)) "PASSED" else "FAILED", "\n")
quit(status = !all(ok))
