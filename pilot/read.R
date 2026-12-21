# Read the compact interleaved (column, count) stream from matrix.py.
read_period <- function(year, draw) {
  base <- paste0("results/", year)
  rows <- read.delim(paste0(base, ".tsv"), colClasses = c("character","character","integer","integer"))
  names <- readLines(paste0(base, ".vocab"), encoding = "UTF-8")
  row_id <- match(rows$htid, draw$htid)
  stopifnot(!anyNA(row_id), all(draw$period[row_id] == year))
  rows$role <- draw$role[row_id]
  rows$bib <- draw$bib[row_id]
  count <- sum(rows$size)
  pairs <- readBin(paste0(base, ".bin"), integer(), n = count * 2, endian = "little", size = 4)
  stopifnot(length(pairs) == 2 * count, !anyDuplicated(names))
  dim(pairs) <- c(2, count)
  matrix <- Matrix::sparseMatrix(i = rep.int(seq_len(nrow(rows)), rows$size),
                                 j = pairs[1, ], x = as.numeric(pairs[2, ]),
                                 dims = c(nrow(rows), length(names)), dimnames = list(NULL, names))
  list(x = matrix, rows = rows)
}

# Preserve the training feature order, including absent columns, in transfer tests.
align_test <- function(x, vocabulary) {
  ids <- match(vocabulary, colnames(x))
  if (!anyNA(ids)) return(x[, ids, drop = FALSE])
  zero <- Matrix::sparseMatrix(i = integer(), j = integer(), x = numeric(), dims = c(nrow(x), 1))
  ids[is.na(ids)] <- ncol(x) + 1L
  out <- cbind(x, zero)[, ids, drop = FALSE]
  colnames(out) <- vocabulary
  out
}
