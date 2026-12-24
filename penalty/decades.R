# The confirmation study with a longer penalty path. See penalty/README.md.
# Usage on Rapoi: Rscript penalty/decades.R fit|transfer TASK, with TASK from 0 to 12.
# Reads the frozen study through the link confirmroot. Writes only to results/.
#
# "fit" repeats confirm/model.R: up to five training designs per decade. "transfer"
# repeats confirm/transfer.R: every decade's model reads every decade's test books.
# Each fit keeps the original penalty choice and the choice on the longer path.
args <- commandArgs(TRUE)
stage <- args[1]
years <- c(1800L, 1820L, 1830L, 1840L, 1860L, 1880L, 1900L, 1920L, 1940L, 1960L, 1980L, 1990L, 2000L)
year <- years[as.integer(args[2]) + 1L]
stopifnot(stage %in% c("fit", "transfer"), !is.na(year))
home <- normalizePath(".")
setwd("confirmroot")
source("confirm/common.R")
suppressPackageStartupMessages(library(glmnet))
setwd(home)
source("penalty/common.R")
picks <- c("original", "extended")
result <- function(kind, y) file.path(home, "results", sprintf("%s-%d.rds", kind, y))
save_ok <- function(x, path) {
  saveRDS(x, paste0(path, ".part"))
  stopifnot(file.rename(paste0(path, ".part"), path))
}

fit_decade <- function() {
  setwd("confirmroot")
  d <- load_draw(year)
  setwd(home)
  r <- d$rows
  tr_books <- with(d$draw, htid[role == "train"])
  test_books <- with(d$draw, htid[role == "test"])
  n <- length(tr_books)
  te <- which(r$role == "test")
  ca <- which(r$role == "calibrate")
  truth <- r$tier == 0
  test_idx <- match(r$htid[te], test_books)
  stopifnot(length(test_books) == 200, sum(d$draw$role == "calibrate") == 120)
  # Same bootstrap samples as the published intervals
  set.seed(13771 + year)
  w <- cbind(1L, rmultinom(999, length(test_books), rep(1, length(test_books))))
  variants <- list(full = n, masked = n, standard = n, baseline = 500L)
  if (n > 2000) variants$intermediate <- 2000L
  path <- extend_path(35L, .04, 30L)
  one <- function(name) {
    cap <- variants[[name]]
    tr <- which(r$htid %in% head(tr_books, cap) & (r$tier <= 1 | name %in% c("full", "masked")))
    y <- truth[tr]
    x <- d$x[tr, , drop = FALSE]
    v <- pilot_vocab(x, 30000L, mask = name == "masked")
    x <- x[, v, drop = FALSE]
    freq <- colSums(x)
    weight <- function(x) as(dfm_ppmi_worker(x, freq / sum(freq), sum(freq)), "dgCMatrix")
    model <- glmnet(weight(x), as.integer(y), family = "binomial", alpha = .5,
                    nlambda = path$n, lambda.min.ratio = path$ratio)
    pred <- predict(model, weight(d$x[ca, v]), type = "response")
    event <- factor(truth[ca], levels = c(FALSE, TRUE))
    cal <- apply(pred, 2, function(p) yardstick::average_precision_vec(event, p, event_level = "second"))
    steps <- pick_steps(cal, 35L)
    held <- weight(d$x[te, v])
    chosen <- lapply(picks, function(k) {
      s <- steps[[k]]
      p <- as.vector(predict(model, held, s = model$lambda[s], type = "response"))
      scores <- pilot_metrics(truth[te], p, truth[ca], pred[, s])
      boot <- book_ap(truth[te], p, test_idx, w)
      stopifnot(all(is.finite(boot)), abs(boot[1] - scores$ap) < 1e-8)
      list(metrics = data.frame(year, method = name, pick = k, step = s, path = length(cal), code = model$jerr, cap,
                                train_pages = length(tr), lambda = model$lambda[s], cal_ap = cal[[s]], scores),
           boot = data.frame(year, method = name, pick = k, replicate = 0:999, ap = boot),
           reader = list(freq = freq, beta = setNames(as.numeric(model$beta[, s]), v), intercept = model$a0[[s]]))
    })
    names(chosen) <- picks
    message(year, " ", name, " steps ", steps[1], " -> ", steps[2], " of ", length(cal), " AP ",
            paste(vapply(chosen, function(z) sprintf("%.4f", z$metrics$ap), character(1)), collapse = " -> "))
    chosen
  }
  fits <- setNames(pair_jobs(names(variants), one), names(variants))
  save_ok(list(metrics = do.call(rbind, lapply(fits, function(f) do.call(rbind, lapply(f, "[[", "metrics")))),
               boot = do.call(rbind, lapply(fits, function(f) do.call(rbind, lapply(f, "[[", "boot")))),
               readers = lapply(fits[c("full", "masked")], function(f) lapply(f, "[[", "reader"))), result("fit", year))
}

transfer_decade <- function() {
  setwd("confirmroot")
  draw <- read.delim("results/draw.tsv", colClasses = "character")
  check_book_roles(draw)
  d <- read_period(year, draw)
  setwd(home)
  ix <- which(d$rows$role == "test")
  y <- d$rows$tier[ix] == 0L
  held <- d$x[ix, , drop = FALSE]
  rm(d)
  invisible(gc())
  own <- readRDS(result("fit", year))$metrics
  event <- factor(y, levels = c(FALSE, TRUE))
  compare <- function(method) {
    do.call(rbind, lapply(years, function(from) {
      readers <- readRDS(result("fit", from))$readers[[method]]
      do.call(rbind, lapply(picks, function(k) {
        m <- readers[[k]]
        stopifnot(identical(names(m$freq), names(m$beta)))
        at <- match(names(m$freq), colnames(held))
        have <- which(!is.na(at))
        totals <- rowSums(held[, at[have], drop = FALSE])
        used <- have[m$beta[have] != 0]
        z <- held[, at[used], drop = FALSE]
        N <- sum(m$freq)
        marginal <- rep.int(m$freq[used] / N, diff(z@p))
        z@x <- pmax(0, log((z@x / N) / ((totals[z@i + 1L] / N) * marginal), base = 10))
        pred <- plogis(as.numeric(z %*% m$beta[used]) + m$intercept)
        ap <- yardstick::average_precision_vec(event, pred, event_level = "second")
        if (from == year) stopifnot(abs(ap - own$ap[own$method == method & own$pick == k]) < 1e-8)
        data.frame(from, to = year, method, pick = k, pages = length(y), positive = sum(y), ap)
      }))
    }))
  }
  save_ok(do.call(rbind, pair_jobs(c("full", "masked"), compare)), result("transfer", year))
  message(year, " read by ", length(years), " decades")
}

if (file.exists(result(stage, year))) {
  message("Already finished: ", stage, " ", year)
} else if (stage == "fit") {
  fit_decade()
} else {
  transfer_decade()
}
memory_log()
