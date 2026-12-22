# Synthetic check that the longer search contains the original one. Run from the project root.
source("v6/refit.R")
set.seed(846)
n <- 2400
role <- rep(c("train", "calibrate", "test"), c(1400, 400, 600))
truth <- sample(c(TRUE, FALSE), n, replace = TRUE)
noise <- matrix(rpois(n * 60, .6), n, dimnames = list(NULL, paste0("word", 1:60, "_nn")))
x <- cbind(democracy_nn = as.integer(truth), democratic_jj = rpois(n, 1), liberty_nn = rpois(n, 1), free_jj = rpois(n, 1),
           freedom_nn = rpois(n, 1), freeman_nn = rpois(n, 1), liberal_jj = rpois(n, 1),
           party_nn = rpois(n, .5 + truth), state_nn = rpois(n, 2 - truth), noise)
x <- as(x, "dgCMatrix")
freq <- setNames(as.numeric(crossprod(x, as.numeric(role == "train"))), colnames(x))
stopifnot(identical(hidden6(freq, "democracy", "exact"), "democracy"),
          setequal(hidden6(freq, "democracy", "family"), c("democracy", "democratic")),
          setequal(hidden6(freq, "liberty", "family"), "liberty"),
          setequal(hidden6(freq, "freedom", "family"), c("freedom", "free")),
          identical(hidden6(freq, "liberty", "shared"), terms6))
w <- ifelse(role == "train" & !truth, 16, 1)
h <- rep(1:120, each = 20)
z <- transform6(x, freq, terms6)
old <- elastic6(z, truth, role, w, rep(TRUE, n), h)
new <- path6(z, truth, role, w, rep(TRUE, n), h)
same <- intersect(names(old$metrics), names(new$original$metrics))
same <- setdiff(same, "path")
stopifnot(isTRUE(all.equal(old$metrics[same], new$original$metrics[same], tolerance = 1e-6, check.attributes = FALSE)),
          isTRUE(all.equal(old$beta, new$original$beta, tolerance = 1e-5)),
          new$extended$metrics$cal_ap >= new$original$metrics$cal_ap, length(new$cal) > cfg$lambda_count)
# Weights, intercept and training counts must be enough to rebuild the page scores.
te <- role == "test"
b <- new$extended$beta
again <- as(dfm_ppmi_worker(x[te, names(b)], freq[names(b)] / sum(freq[names(b)]), sum(freq[names(b)])), "dgCMatrix")
stopifnot(max(abs(plogis(as.numeric(again %*% b) + new$extended$intercept) - new$extended$score)) < 1e-8,
          max(abs(pack_score(new$extended$score) / 1000 - qlogis(new$extended$score))) < 6e-4)
cat("Longer-search, word-family and score-rebuilding checks passed.\n")
