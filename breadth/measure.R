# Functions that measure how alike pages are. See breadth/protocol.md.
suppressPackageStartupMessages(library(Matrix))
kinds <- c("democracy", "liberty", "freedom", "other")

#' Read one sample and decade written by pages.py
#'
#' @param base Path without extension.
#' @return List with `books`, `rows` (one per page; `book` is the place in the random order) and `x`, a sparse page-by-word count matrix.
read_sample <- function(base) {
  books <- read.delim(paste0(base, ".books"), quote = "", colClasses = c(bib = "character"))
  rows <- read.delim(paste0(base, ".tsv"), quote = "")
  words <- readLines(paste0(base, ".words"), encoding = "UTF-8")
  v <- matrix(readBin(paste0(base, ".bin"), "integer", 2 * sum(rows$size), 4L), 2)
  x <- sparseMatrix(i = rep(seq_len(nrow(rows)), rows$size), j = v[1, ], x = as.numeric(v[2, ]), dims = c(nrow(rows), length(words)),
                    dimnames = list(NULL, words))
  list(books = books, rows = rows, x = x)
}

#' Number of sampled books with each word, and share of first `other` pages with it
word_counts <- function(d) {
  i <- as(d$x, "TsparseMatrix")
  book <- match(d$rows$book, unique(d$rows$book))
  has <- sparseMatrix(i = book[i@i + 1L], j = i@j + 1L, x = 1, dims = c(max(book), ncol(d$x)))
  first <- d$rows$other == 1
  data.frame(word = colnames(d$x), books = colSums(has > 0), share = colMeans(d$x[first, , drop = FALSE] > 0))
}

#' One vocabulary with one set of weights
#'
#' @param counts List of word_counts() results, one per sample and decade.
#' @param min_books Fewest books, over all samples.
#' @param stop Number of most widespread words to leave out.
#' @return Named weights. `share` is averaged over decades, so each counts equally.
weights_from <- function(counts, min_books = 25, stop = 150) {
  z <- do.call(rbind, counts)
  word <- factor(z$word)
  books <- rowsum(z$books, word)[, 1]
  share <- rowsum(z$share, word)[, 1] / length(counts)
  share <- share[books >= min_books]
  share <- share[rank(-share, ties.method = "first") > stop]
  log(1 / pmax(share, min(share[share > 0])))
}

#' Draw the same number of words from every row, without replacement
#'
#' @param x Sparse page-by-word counts. Rows with fewer than `size` words must be removed first.
#' @return Sparse matrix whose rows each sum to `size`.
draw_words <- function(x, size) {
  t <- as(x, "RsparseMatrix")
  row <- rep(rep(seq_len(nrow(x)), diff(t@p)), t@x)
  col <- rep(t@j + 1L, t@x)
  o <- order(row, runif(length(row)))
  place <- sequence(tabulate(row, nrow(x)))
  keep <- o[place <= size]
  sparseMatrix(i = row[keep], j = col[keep], x = 1, dims = dim(x), dimnames = dimnames(x))
}

unit_rows <- function(m) Diagonal(x = 1 / pmax(sqrt(rowSums(m^2)), 1e-12)) %*% m
weighted <- function(m, w) unit_rows(m %*% Diagonal(x = w))

#' Mean similarity over pairs of different books, for each set of resampling counts
#'
#' @param u Page-by-word matrix with rows of length 1, one page per book.
#' @param n Book-by-resample matrix of how often each book was drawn. Copies of one book are never paired.
pair_similarity <- function(u, n) {
  u <- u[, colSums(u) > 0]
  total <- crossprod(u, n)
  (colSums(total^2) - colSums(n^2)) / (colSums(n)^2 - colSums(n^2))
}

#' Mean Jensen-Shannon divergence (bits) between bundles of pages
bundle_divergence <- function(m, size = 20) {
  b <- nrow(m) %/% size
  if (b < 2) return(NA_real_)
  g <- sample(rep(seq_len(b), length.out = b * size))
  p <- as.matrix(crossprod(m[seq_along(g), , drop = FALSE], sparseMatrix(i = seq_along(g), j = g, x = 1)))
  p <- p / rep(colSums(p), each = nrow(p))
  h <- function(v) -colSums(v * log2(pmax(v, 1e-300)))
  own <- h(p)
  half <- seq_len(b %/% 2)
  mean(h((p[, half, drop = FALSE] + p[, half + b %/% 2, drop = FALSE]) / 2) - (own[half] + own[half + b %/% 2]) / 2)
}

#' Books to drop because pages of two books nearly match
#'
#' @param x Counts restricted to the vocabulary.
#' @param book Place in the random order. The later book of each pair is dropped.
near_copies <- function(x, book, w, limit = .8, block = 1500) {
  u <- weighted(x, w)
  drop <- integer()
  for (i in split(seq_len(nrow(u)), (seq_len(nrow(u)) - 1) %/% block)) {
    s <- as.matrix(tcrossprod(u[i, , drop = FALSE], u))
    hit <- which(s > limit, arr.ind = TRUE)
    a <- book[i[hit[, 1]]]
    b <- book[hit[, 2]]
    drop <- union(drop, pmax(a, b)[a != b])
  }
  drop
}

#' Measure one sample and decade
#'
#' @param d Result of read_sample().
#' @param w Named weights.
#' @param nouns Words whose pages are compared with the other pages.
#' @param size Words drawn per page.
#' @param keep Logical per row: pages allowed. `books` optionally limits the books.
#' @param drop Books dropped as near copies.
#' @return List with `table` (one row per noun), and `boot` and `boot_ratio`, resample-by-noun matrices of concentration and the similarity ratio.
measure <- function(d, w, nouns, size = 50, keep = rep(TRUE, nrow(d$rows)), books = NULL, drop = integer(), most = 1000, draws = 20,
                    resamples = 500, seed = 1) {
  use <- intersect(colnames(d$x), names(w))
  x <- d$x[, use]
  w <- w[use]
  ok <- keep & rowSums(x) >= size & !d$rows$book %in% drop & (is.null(books) | d$rows$book %in% books)
  sets <- c(nouns, "other")
  pages <- lapply(setNames(sets, sets), function(k) which(ok & d$rows[[k]] > 0))
  common <- sort(Reduce(intersect, lapply(pages, function(i) d$rows$book[i])))
  common <- head(common, most)
  n <- length(common)
  if (n < 50) return(NULL)
  pages <- lapply(pages, function(i) split(i[d$rows$book[i] %in% common], factor(d$rows$book[i][d$rows$book[i] %in% common], common)))
  set.seed(seed)
  count <- cbind(1, rmultinom(resamples, n, rep(1, n)))
  one <- function(i) i[sample.int(length(i), 1)]
  sims <- js <- 0
  for (r in seq_len(draws)) {
    m <- lapply(pages, function(p) draw_words(x[vapply(p, one, 1L), ], size))
    sims <- sims + sapply(m, function(v) pair_similarity(weighted(v, w), count)) / draws
    js <- js + sapply(m, bundle_divergence) / draws
  }
  # Two pages of one book, at least ten pages apart.
  within <- sapply(pages, function(p) {
    z <- vapply(p, function(i) {
      j <- which(abs(outer(d$rows$seq[i], d$rows$seq[i], "-")) >= 10 & upper.tri(diag(length(i))), arr.ind = TRUE)
      if (nrow(j)) i[j[1, ]] else c(NA_integer_, NA_integer_)
    }, integer(2))
    z <- z[, !is.na(z[1, ]), drop = FALSE]
    if (ncol(z) < 30) return(NA_real_)
    a <- weighted(draw_words(x[z[1, ], ], size), w)
    b <- weighted(draw_words(x[z[2, ], ], size), w)
    mean(rowSums(a * b))
  })
  ratio <- sims[, nouns, drop = FALSE] / sims[, "other"]
  conc <- 1 - (1 - sims[, nouns, drop = FALSE]) / (1 - sims[, "other"])
  table <- data.frame(noun = nouns, books = n, similarity = sims[1, nouns], similarity_other = sims[1, "other"],
                      concentration = conc[1, ], low = apply(conc[-1, , drop = FALSE], 2, quantile, .025),
                      high = apply(conc[-1, , drop = FALSE], 2, quantile, .975), ratio = ratio[1, ],
                      ratio_low = apply(ratio[-1, , drop = FALSE], 2, quantile, .025),
                      ratio_high = apply(ratio[-1, , drop = FALSE], 2, quantile, .975),
                      within = within[nouns], within_other = within["other"], js = js[nouns], js_other = js["other"],
                      js_concentration = 1 - js[nouns] / js["other"], row.names = NULL)
  list(table = table, boot = conc[-1, , drop = FALSE], boot_ratio = ratio[-1, , drop = FALSE])
}
