# Synthetic check of the evidence code. Run from the project root.
source("diversity/evidence.R")
set.seed(11)
n <- 3000
kind <- sample(c("greek", "party", "none"), n, replace = TRUE, prob = c(.15, .15, .7))
y <- kind != "none"
noise <- matrix(rpois(n * 80, .5), n, dimnames = list(NULL, paste0("word", 1:80, "_nn")))
x <- cbind(athens_nnp = rpois(n, 1.5 * (kind == "greek") + .02), sparta_nnp = rpois(n, 1.5 * (kind == "greek") + .02),
           vote_nn = rpois(n, 1.5 * (kind == "party") + .05), vote_vb = rpois(n, (kind == "party") + .05),
           party_nn = rpois(n, 2 * (kind == "party") + .05), noise)
x <- as(x, "dgCMatrix")
tr <- 1:1500
ca <- 1501:2000
te <- 2001:2600
pg <- which(y & seq_len(n) > 2600)
args <- list(x[tr, ], x[ca, ], x[te, ], x[pg, ], y[tr], y[ca], y[te], 5L)
z <- do.call(fit_linear, args)
if (requireNamespace("xgboost") && packageVersion("xgboost") < "3.2") z <- c(z, do.call(fit_tree, args))
for (k in names(z)) {
  e <- z[[k]]$evidence
  stopifnot(nrow(e) == length(pg), "vote" %in% colnames(e), !any(grepl("_", colnames(e))), z[[k]]$metrics$ap > .8)
  top <- function(g) names(sort(colSums(pmax(as.matrix(e[kind[pg] == g, ]), 0)), decreasing = TRUE))
  stopifnot(all(c("athens", "sparta") %in% top("greek")[1:3]), all(c("party", "vote") %in% top("party")[1:3]))
  if (k %in% c("elastic", "svm", "bayes")) {
    gap <- z[[k]]$score - rowSums(e)
    stopifnot(diff(range(gap)) < 1e-8)
  }
}
b <- rep(letters[1:4], c(10, 2, 1, 7))
i <- sample_pages(b, 9, 3)
stopifnot(length(i) == 9, max(table(b[i])) == 3, !anyDuplicated(i))
cat("Evidence, score and page-sampling checks passed for:", names(z), "\n")
