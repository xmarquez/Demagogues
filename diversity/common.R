# Shared functions for clustering pages by evidence. See diversity/protocol.md.
suppressPackageStartupMessages(library(Matrix))

#' Average signed evidence over the draws that left each page's book out
#'
#' @param parts List of lists with `pages` (row numbers) and `evidence` (sparse, by spelling).
#' @param n Total number of pages.
#' @return Sparse page-by-spelling matrix.
average_evidence <- function(parts, n) {
  words <- sort(unique(unlist(lapply(parts, function(p) colnames(p$evidence)))))
  total <- sparseMatrix(i = integer(), j = integer(), x = numeric(), dims = c(n, length(words)))
  times <- numeric(n)
  for (p in parts) {
    e <- as(p$evidence, "TsparseMatrix")
    total <- total + sparseMatrix(i = p$pages[e@i + 1L], j = match(colnames(p$evidence), words)[e@j + 1L], x = e@x,
                                  dims = dim(total))
    times[p$pages] <- times[p$pages] + 1
  }
  out <- as(Diagonal(x = 1 / pmax(times, 1)) %*% total, "CsparseMatrix")
  dimnames(out) <- list(NULL, words)
  out
}

#' Positive evidence as shares of each page's total
#'
#' @param e Signed evidence matrix.
#' @return List with `share` (rows sum to 1, or 0 if there is none), `total` and `words` per page.
evidence_shares <- function(e) {
  e@x <- pmax(e@x, 0)
  e <- drop0(e)
  total <- rowSums(e)
  share <- as(Diagonal(x = 1 / pmax(total, 1e-12)) %*% e, "CsparseMatrix")
  colnames(share) <- colnames(e)
  list(share = share, total = total, words = rowSums(e > 0))
}

#' Principal components of square-root shares
#'
#' @param share Page-by-word shares.
#' @param dims Number of components.
#' @param min_pages Fewest pages a word must be used on.
#' @param fit Rows used to learn the components. Other rows are projected.
#' @return Matrix of scores, one row per page, with the fitted centre and rotation as attributes.
hellinger_pca <- function(share, dims = 30L, min_pages = 10L, fit = seq_len(nrow(share))) {
  h <- share
  h@x <- sqrt(h@x)
  h <- h[, colSums(h[fit, , drop = FALSE] > 0) >= min_pages, drop = FALSE]
  centre <- colMeans(h[fit, , drop = FALSE])
  set.seed(4)
  sv <- irlba::irlba(h[fit, , drop = FALSE], nv = dims, center = centre, maxit = 2000)
  score <- as.matrix(h %*% sv$v) - rep(1, nrow(h)) %*% crossprod(centre, sv$v)
  attr(score, "explained") <- sum(sv$d^2) / (sum(h[fit, ]@x^2) - length(fit) * sum(centre^2))
  unname(score)
}

ari <- function(x, y) {
  tab <- table(x, y)
  a <- sum(choose(rowSums(tab), 2))
  b <- sum(choose(colSums(tab), 2))
  e <- a * b / choose(sum(tab), 2)
  if ((a + b) / 2 == e) return(NA_real_)
  (sum(choose(tab, 2)) - e) / ((a + b) / 2 - e)
}

#' K-means with a fixed seed
#' @return kmeans object.
groups_of <- function(score, k, seed = 1L, starts = 25L) {
  set.seed(seed)
  suppressWarnings(kmeans(score, k, nstart = starts, iter.max = 200))
}

nearest <- function(score, centers) {
  max.col(2 * tcrossprod(score, centers) - rep(1, nrow(score)) %o% rowSums(centers^2), ties.method = "first")
}

#' Communities in a network of nearest neighbours
#' @param score Page scores.
#' @param n Neighbours per page.
#' @return Community number per page.
network_groups <- function(score, n = 15L) {
  d <- as.matrix(dist(score))
  diag(d) <- Inf
  near <- t(apply(d, 1, function(v) order(v)[seq_len(n)]))
  g <- igraph::graph_from_edgelist(cbind(rep(seq_len(nrow(near)), n), as.vector(near)), directed = FALSE)
  set.seed(1)
  as.integer(igraph::membership(igraph::cluster_louvain(igraph::simplify(g))))
}

#' Words that carry most evidence in a group
#'
#' @param share Page-by-word shares.
#' @param group Group per page.
#' @param n Words to return.
#' @param contrast Rank by the difference from other pages, not by the share itself.
#' @return Named list of character vectors.
leading_words <- function(share, group, n = 15L, contrast = TRUE) {
  lapply(split(seq_along(group), group), function(i) {
    v <- colMeans(share[i, , drop = FALSE])
    if (contrast) v <- v - colMeans(share[-i, , drop = FALSE])
    names(head(sort(v, decreasing = TRUE), n))
  })
}

#' Rank correlation of two sets of distances between the same pages
#'
#' @param a,b Page-by-dimension score matrices with matching rows.
#' @param record Catalogue record per page. Pairs from one record are left out.
#' @param n Number of page pairs to sample.
#' @return Spearman correlation.
distance_agreement <- function(a, b, record, n = 200000L) {
  set.seed(9)
  i <- sample.int(nrow(a), n, replace = TRUE)
  j <- sample.int(nrow(a), n, replace = TRUE)
  ok <- record[i] != record[j]
  gap <- function(m) sqrt(rowSums((m[i[ok], , drop = FALSE] - m[j[ok], , drop = FALSE])^2))
  cor(gap(a), gap(b), method = "spearman")
}

#' Scores with the same spread but no groups
#'
#' Draws each principal component independently from a normal distribution with the observed variance.
no_groups <- function(score, seed) {
  set.seed(seed)
  sapply(seq_len(ncol(score)), function(j) rnorm(nrow(score), 0, sd(score[, j])))
}
tightness <- function(fit) fit$tot.withinss / fit$totss
