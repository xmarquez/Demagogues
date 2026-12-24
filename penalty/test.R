# Synthetic check, run from the project root. A longer path must leave the original
# search unchanged and must notice when the best penalty lies beyond it.
suppressPackageStartupMessages({library(Matrix); library(quanteda); library(glmnet)})
for (f in c("R/pilot_validation.R", "R/dfm_functions.R", "v2/model.R", "penalty/common.R")) source(f)
set.seed(4)
n <- 1800L
p <- 400L
effect <- c(rnorm(150, 0, .35), rep(0, p - 150))
z <- matrix(rpois(n * p, .6), n, dimnames = list(NULL, sprintf("w%03d_nn", 1:p)))
truth <- as.vector(runif(n) < plogis(-1.2 + scale(z, scale = FALSE) %*% effect))
z <- as(as(z, "CsparseMatrix"), "dgCMatrix")
tr <- 1:900
ca <- 901:1350
te <- 1351:1800
for (alpha in c(.1, .5)) {
  cfg <- list(alpha = alpha, lambda_count = 35L, lambda_ratio = .04)
  old <- v2_elastic(z[tr, ], truth[tr], z[ca, ], z[te, ], truth[ca], cfg)
  new <- elastic_path(z[tr, ], truth[tr], z[ca, ], z[te, ], truth[ca], truth[te], alpha)
  o <- new$picks[new$picks$pick == "original", ]
  b <- old$beta[old$beta != 0]
  stopifnot(abs(o$lambda / old$selected - 1) < 1e-10, identical(names(b), names(new$beta$original)),
            max(abs(b - new$beta$original)) < 1e-10,
            abs(o$ap - v2_score(old, "elastic", truth[ca], truth[te])$ap) < 1e-12,
            new$picks$cal_ap[2] >= new$picks$cal_ap[1])
  print(new$picks[c("pick", "step", "path", "lambda", "cal_ap", "ap", "nonzero")])
}
stopifnot(identical(pick_steps(c(.1, .2, .3, .25), 2L), c(original = 2L, extended = 3L)))
stopifnot(identical(names(pick_steps(c(s0 = .1, s1 = .2), 1L)), c("original", "extended")))
cat("The original search is reproduced exactly inside the longer path.\n")
