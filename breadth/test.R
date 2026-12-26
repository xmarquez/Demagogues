# Synthetic checks. Run from the project root: Rscript breadth/test.R
source("breadth/measure.R")
set.seed(3)
words <- paste0("w", 1:600)
topics <- lapply(1:12, function(k) prop.table(rexp(600) * ifelse(seq_len(600) %% 12 == k - 1, 12, 1)))
#' Books with one democracy page from the first `spread` topics and one page from any topic
fake <- function(n, spread, long = 200) {
  page <- function(k, size) tabulate(sample(600, size, TRUE, topics[[k]]), 600)
  x <- rbind(t(sapply(seq_len(n), function(i) page(sample(spread, 1), long))), t(sapply(seq_len(n), function(i) page(sample(12, 1), 200))))
  dimnames(x) <- list(NULL, words)
  list(rows = data.frame(book = rep(seq_len(n), 2), seq = rep(c(1, 50), each = n), democracy = rep(1:0, each = n),
                         other = rep(0:1, each = n)), x = as(x, "dgCMatrix"))
}
w <- setNames(rep(1, 600), words)
run <- function(...) measure(fake(...), w, "democracy", draws = 5, resamples = 200)
same <- run(400, 12)$table
narrow <- run(400, 3)$table
tight <- run(400, 1)$table
longer <- run(400, 3, long = 900)$table
stopifnot(same$low < 0, same$high > 0, narrow$low > same$high, tight$low > narrow$high, narrow$js_concentration > same$js_concentration)
stopifnot(abs(longer$concentration - narrow$concentration) < .02)

# Pair similarity against a direct calculation, with and without resampling.
u <- weighted(rsparsematrix(30, 40, .4, rand.x = function(k) rpois(k, 2) + 1), rep(1, 40))
s <- as.matrix(tcrossprod(u))
k <- c(2, 0, rep(1, 28))
direct <- function(k) {
  p <- k %o% k
  diag(p) <- 0
  sum(s * p) / sum(p)
}
got <- pair_similarity(u, cbind(1, k))
stopifnot(abs(got[1] - direct(rep(1, 30))) < 1e-10, abs(got[2] - (sum(s * (k %o% k)) - sum(k^2)) / (sum(k)^2 - sum(k^2))) < 1e-10)

z <- draw_words(as(matrix(rpois(500, 4), 10, dimnames = list(NULL, 1:50)), "dgCMatrix"), 60)
stopifnot(all(rowSums(z) == 60))
d <- fake(40, 12)
d$x <- rbind(d$x[1:40, ], d$x[41:79, ], d$x[5, , drop = FALSE])
stopifnot(identical(as.integer(near_copies(d$x, d$rows$book, w, limit = .99)), 40L))
cat("Breadth, page length, resampling, word draws and near copies: all checks passed\n")
