#' Convert positive elastic-net coefficients to a ranked probability distribution
#'
#' @param beta Finite named numeric vector with distinct word_POS training features.
#'   The intercept must be excluded. Missing coefficients are implicitly zero.
#' @param collapse_pos If TRUE, combine positive mass for POS variants of a word.
#' @return Named vector of positive mass in descending order, breaking ties by name.
coefficient_mass <- function(beta, collapse_pos = TRUE) {
  stopifnot(is.numeric(beta), !is.null(names(beta)), !anyNA(names(beta)),
            all(nzchar(names(beta))), !anyDuplicated(names(beta)),
            all(is.finite(beta)), any(beta > 0))
  b <- beta[beta > 0]
  if (collapse_pos) {
    keys <- sub("_[^_]+$", "", names(b))
    b <- rowsum(matrix(b, ncol = 1L), keys, reorder = FALSE)
    b <- setNames(as.numeric(b), rownames(b))
  }
  b[order(-b, names(b), method = "radix")] / sum(b)
}

#' Shannon entropy for a probability vector, in bits
#'
#' @param p Nonnegative probabilities summing to one. Zeros contribute zero.
#' @return Scalar entropy in bits.
coefficient_entropy <- function(p) {
  stopifnot(all(is.finite(p)), all(p >= 0), abs(sum(p) - 1) < 1e-8)
  p <- p[p > 0]
  -sum(p * log2(p))
}

#' Compare ranked positive coefficient distributions on their union
#'
#' @param p,q Ranked probability vectors from coefficient_mass().
#' @param k Number of terms to compare on each ranked list, at least two.
#' @return One row with shared top terms, Spearman correlation (unlisted terms tied
#'   at k + 1), cosine similarity and unsmoothed Jensen-Shannon divergence in bits.
coefficient_agreement <- function(p, q, k = 50L) {
  stopifnot(k >= 2, k == as.integer(k), length(p) >= k, length(q) >= k,
            !is.null(names(p)), !is.null(names(q)), !anyDuplicated(names(p)),
            !anyDuplicated(names(q)), !is.unsorted(-p), !is.unsorted(-q))
  a <- head(names(p), k)
  b <- head(names(q), k)
  both <- union(a, b)
  rho <- stats::cor(match(both, a, nomatch = k + 1L),
                    match(both, b, nomatch = k + 1L), method = "spearman")
  keys <- union(names(p), names(q))
  x <- unname(p[match(keys, names(p))])
  y <- unname(q[match(keys, names(q))])
  x[!keys %in% names(p)] <- 0
  y[!keys %in% names(q)] <- 0
  js <- coefficient_entropy((x + y) / 2) -
    (coefficient_entropy(x) + coefficient_entropy(y)) / 2
  data.frame(shared = length(intersect(a, b)), rho = rho,
             cosine = sum(x * y) / sqrt(sum(x^2) * sum(y^2)), js_bits = js)
}
