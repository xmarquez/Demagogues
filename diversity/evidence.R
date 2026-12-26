# Fit four readers on one decade of the v6 democracy sample and record, page by page,
# how much each word contributed to their scores. See diversity/protocol.md.
# Usage on Rapoi: Rscript diversity/evidence.R YEAR CORES. Reads the links `checks`,
# `design` and `old` to the v6 run. Writes page-level (private) results to results/.
if (dir.exists("old/lib-candidate")) .libPaths(c(normalizePath("old/lib-candidate"), .libPaths()))
source("v6/fit.R")
source("penalty/common.R")
suppressPackageStartupMessages({
  library(LiblineaR)
  library(xgboost)
})
readers <- c("elastic", "svm", "bayes", "tree")

#' Sample pages with at most `cap` per record
#'
#' @param bib Record per candidate page.
#' @param n Pages wanted.
#' @param cap Largest number of pages from one record.
#' @return Sorted positions into `bib`.
sample_pages <- function(bib, n, cap) {
  i <- sample.int(length(bib))
  i <- i[ave(seq_along(i), bib[i], FUN = seq_along) <= cap]
  sort(head(i, n))
}

#' Contributions of the words on each page, summed over parts of speech
#'
#' @param m Sparse page-by-feature matrix of contributions, columns in word_POS form.
#' @return Sparse page-by-spelling matrix.
by_word <- function(m) {
  word <- sub("_[^_]+$", "", colnames(m))
  u <- unique(word)
  drop0(m %*% sparseMatrix(i = seq_along(word), j = match(word, u), x = 1, dims = c(length(word), length(u)),
                           dimnames = list(NULL, u)))
}

unit6 <- function(z) as(Diagonal(x = 1 / pmax(sqrt(rowSums(z^2)), 1e-12)) %*% z, "CsparseMatrix")
logtf <- function(m) {
  m@x <- 1 + log(m@x)
  m
}
scaled <- function(m, w) {
  out <- as(m %*% Diagonal(x = w), "CsparseMatrix")
  dimnames(out) <- list(NULL, colnames(m))
  out
}
report <- function(reader, cal, test, cy, ty, step) {
  data.frame(reader, step, cal_ap = ap(cy, cal), ap = ap(ty, test), roc = auc(ty, test))
}

#' Fit the elastic net, SVM and naive Bayes readers on one draw
#'
#' @param x,ca,te,pg Count matrices for training, calibration, test and evidence pages.
#' @param y,cy,ty Labels for the first three.
#' @param seed Seed for the SVM solver.
#' @return Named list per reader with `metrics`, `evidence` (signed) and page `score`.
fit_linear <- function(x, ca, te, pg, y, cy, ty, seed) {
  freq <- setNames(colSums(x), colnames(x))
  weigh <- function(m) as(dfm_ppmi_worker(m, freq / sum(freq), sum(freq)), "dgCMatrix")
  zx <- weigh(x)
  zc <- weigh(ca)
  zt <- weigh(te)
  zp <- weigh(pg)
  path <- extend_path(cfg$lambda_count, cfg$lambda_ratio, 40L)
  fit <- glmnet(zx, as.integer(y), family = "binomial", alpha = .1, nlambda = path$n, lambda.min.ratio = path$ratio)
  stopifnot(fit$jerr == 0)
  cal <- as.matrix(predict(fit, zc, type = "link"))
  best <- which.max(apply(cal, 2, function(p) ap(cy, p)))
  b <- as.numeric(fit$beta[, best])
  score <- function(m) as.numeric(m %*% b) + fit$a0[best]
  out <- list(elastic = list(metrics = report("elastic", cal[, best], score(zt), cy, ty, best),
                             evidence = by_word(scaled(zp, b)), score = score(zp)))
  set.seed(seed)
  model <- LiblineaR(as(unit6(zx), "RsparseMatrix"), factor(y, levels = c(FALSE, TRUE)), type = 1, cost = .1, bias = 1,
                     epsilon = .01)
  w <- as.numeric(model$W) * if (as.character(model$ClassNames[1]) == "TRUE") 1 else -1
  margin <- function(m) as.numeric(m %*% head(w, -1)) + tail(w, 1)
  up <- unit6(zp)
  colnames(up) <- colnames(pg)
  out$svm <- list(metrics = report("svm", margin(unit6(zc)), margin(unit6(zt)), cy, ty, NA),
                  evidence = by_word(scaled(up, head(w, -1))), score = margin(up))
  tf <- logtf(x)
  share <- function(rows) {
    count <- colSums(tf[rows, , drop = FALSE]) + .1
    count / sum(count)
  }
  nb <- log(share(y)) - log(share(!y))
  post <- function(m) as.numeric(logtf(m) %*% nb) + qlogis(mean(y))
  out$bayes <- list(metrics = report("bayes", post(ca), post(te), cy, ty, NA),
                    evidence = by_word(scaled(logtf(pg), nb)), score = post(pg))
  out
}

#' Fit XGBoost on one draw and take SHAP values for the evidence pages
#'
#' @inheritParams fit_linear
#' @param chunk Pages explained at a time. SHAP output has one dense column per feature.
#' @return List holding the `tree` reader, with `absent`, the total positive and
#'   negative credit given to words that are not on the page.
fit_tree <- function(x, ca, te, pg, y, cy, ty, seed, chunk = 100L) {
  dm <- function(m, label = NULL) {
    if (is.null(label)) xgb.DMatrix(m, nthread = 1) else xgb.DMatrix(m, label = as.numeric(label), nthread = 1)
  }
  valid <- dm(ca, cy)
  set.seed(seed)
  model <- xgb.train(list(objective = "binary:logistic", max_depth = 7, eta = .025, subsample = .8, colsample_bytree = .3,
                          lambda = .5, min_child_weight = 1, eval_metric = "aucpr", nthread = 1, tree_method = "hist"),
                     dm(x, y), nrounds = 600, evals = list(validation = valid), early_stopping_rounds = 35, maximize = TRUE,
                     verbose = 0)
  best <- which.max(attr(model, "evaluation_log")[[2]])
  raw <- function(m, ...) predict(model, m, iterationrange = c(1L, best), ...)
  margin <- as.numeric(raw(dm(pg), outputmargin = TRUE))
  parts <- lapply(split(seq_len(nrow(pg)), (seq_len(nrow(pg)) - 1) %/% chunk), function(i) {
    s <- raw(dm(pg[i, , drop = FALSE]), predcontrib = TRUE)
    dim(s) <- c(length(i), ncol(pg) + 1L)
    stopifnot(max(abs(rowSums(s) - margin[i])) < 1e-2)
    s <- s[, seq_len(ncol(pg)), drop = FALSE]
    on <- as(pg[i, , drop = FALSE], "TsparseMatrix")
    here <- sparseMatrix(i = on@i + 1L, j = on@j + 1L, x = s[cbind(on@i + 1L, on@j + 1L)], dims = dim(on))
    s[cbind(on@i + 1L, on@j + 1L)] <- 0
    list(here = here, plus = rowSums(pmax(s, 0)), minus = rowSums(pmin(s, 0)))
  })
  here <- do.call(rbind, lapply(parts, `[[`, "here"))
  colnames(here) <- colnames(pg)
  absent <- data.frame(plus = unlist(lapply(parts, `[[`, "plus")), minus = unlist(lapply(parts, `[[`, "minus")))
  list(tree = list(metrics = report("tree", as.numeric(raw(valid)), as.numeric(raw(dm(te))), cy, ty, best),
                   evidence = by_word(here), score = margin, absent = absent))
}

# Everything one decade needs, loaded once and shared by the parallel fits.
load_decade <- function(year, n_pages = 3000L, cap = 3L) {
  d <- load_meta(year)
  m <- d$m[d$m$frame == "democracy", ]
  yes <- d$r$mask %% 2L == 1L
  bib <- d$a$bib[match(d$r$htid, d$a$htid)]
  inside <- d$r$htid %in% m$htid
  set.seed(18600L + year)
  # Pages without any of the three nouns were already sampled at 1 in 16 in training books.
  thin <- d$r$role != "train" | yes | d$r$mask == 0L | runif(nrow(d$r)) < 1 / 16
  rows <- which(inside & thin)
  r <- cbind(d$r[rows, ], bib = bib[rows], yes = yes[rows])
  draws <- split(m$htid, m$draw)
  records <- lapply(split(m$bib, m$draw), unique)
  left_out <- sapply(as.character(1:5), function(k) !r$bib %in% records[[k]])
  pool <- which(r$role == "train" & r$yes & rowSums(left_out) > 0)
  chosen <- pool[sample_pages(r$bib[pool], n_pages, cap)]
  pages <- c(chosen, which(r$role == "test" & r$yes))
  x <- read_x(d, rows)
  gone <- grepl("^democra", colnames(x))
  message(year, ": ", nrow(r), " pages, ", length(chosen), " to cluster from ", length(unique(r$bib[chosen])),
          " records, ", length(pages) - length(chosen), " held back, ", sum(gone), " hidden features")
  list(r = r, x = x[, !gone], draws = draws, pages = pages, left_out = left_out[pages, ])
}

run_one <- function(d, draw, kind, year) {
  dest <- sprintf("results/%s-%s-%d.rds", year, kind, draw)
  if (file.exists(dest)) return(dest)
  tr <- which(d$r$htid %in% d$draws[[as.character(draw)]] & d$r$role == "train")
  ca <- which(d$r$role == "calibrate")
  te <- which(d$r$role == "test")
  pg <- d$pages[d$left_out[, draw]]
  stopifnot(!any(d$r$bib[pg] %in% d$r$bib[tr]))
  freq <- colSums(d$x[tr, , drop = FALSE])
  v <- head(order(-freq, colnames(d$x), method = "radix"), 30000L)
  v <- v[freq[v] > 0]
  take <- function(i) d$x[i, v, drop = FALSE]
  fit <- if (kind == "tree") fit_tree else fit_linear
  y <- d$r$yes
  z <- fit(take(tr), take(ca), take(te), take(pg), y[tr], y[ca], y[te], 91000L + year + draw)
  for (k in names(z)) {
    z[[k]]$metrics <- cbind(year, draw, train_pages = length(tr), train_pos = sum(y[tr]), z[[k]]$metrics)
    message(year, " draw ", draw, " ", k, " test AP ", round(z[[k]]$metrics$ap, 4), " ROC ", round(z[[k]]$metrics$roc, 4))
  }
  saveRDS(list(year = year, draw = draw, pages = match(pg, d$pages), readers = z), paste0(dest, ".part"))
  stopifnot(file.rename(paste0(dest, ".part"), dest))
  dest
}

if (sys.nframe() == 0L) {
  args <- as.integer(commandArgs(TRUE))
  year <- args[1]
  d <- load_decade(year)
  plain <- by_word(d$x[d$pages, ])
  saveRDS(list(pages = d$r[d$pages, ], left_out = d$left_out, counts = plain[, colSums(plain > 0) > 0]),
          sprintf("results/%s-pages.rds", year))
  gc()
  # Trees take longest, so start them first.
  jobs <- rbind(expand.grid(draw = 1:5, kind = "tree", stringsAsFactors = FALSE),
                expand.grid(draw = 1:5, kind = "linear", stringsAsFactors = FALSE))
  z <- parallel::mclapply(seq_len(nrow(jobs)), function(i) run_one(d, jobs$draw[i], jobs$kind[i], year),
                          mc.cores = args[2], mc.preschedule = FALSE)
  for (v in z) if (!is.character(v) || inherits(v, "try-error")) stop("Failed: ", paste(v, collapse = " "))
  print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
}
