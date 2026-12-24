# Refit every v6 elastic net with a longer penalty search and keep the full weights.
# Usage on Rapoi: Rscript v6/refit.R TASK, from a fresh folder where `checks`, `design`
# and `old` link to the v6 run. Reads those links and writes only to results/.
#
# The first 35 penalties are the original search, so each fit gives the published
# choice ("original") as well as the choice on the whole path ("extended").
source("v6/fit.R")
source("penalty/common.R")
extra6 <- 40L

# Word families for the fits that prepare for clustering by evidence. Unrelated or
# ambiguous spellings (liberal, libertine, freeman, freedmen) stay visible.
families6 <- c(democracy = "^democra",
               liberty = "^(liberty|liberties|libertarian.*)$",
               freedom = "^(free|frees|freed|freer|freest|freeing|freedom.*)$")

#' Spellings to hide for one target and masking rule
#'
#' @param freq Named training counts, names in word_POS form.
#' @param target One of `terms6`.
#' @param mask "exact" hides the target, "shared" and "pair" hide all three nouns,
#'   "family" hides the target and its relatives but leaves the other two nouns visible.
#' @return Character vector of spellings.
hidden6 <- function(freq, target, mask) {
  if (mask == "exact") return(target)
  if (mask %in% c("shared", "pair")) return(terms6)
  stopifnot(mask == "family")
  words <- unique(sub("_[^_]+$", "", names(freq)))
  union(target, grep(families6[[target]], words, value = TRUE))
}

#' Fit one weighted elastic net on the longer path and score both choices
#'
#' Matches elastic6() in weighting, standardisation, selection and scoring.
#'
#' @param z PPMI matrix from transform6().
#' @param truth Logical label per row.
#' @param role "train", "calibrate" or "test" per row.
#' @param weight Observation weight per row.
#' @param eligible Rows that enter this comparison.
#' @param h Volume identifier per row.
#' @return List with elements `original` and `extended`, each holding `metrics`, the
#'   full named `beta` and test `score`, plus `cal`, the calibration score at each step.
path6 <- function(z, truth, role, weight, eligible, h) {
  tr <- which(eligible & role == "train")
  ca <- which(eligible & role == "calibrate")
  te <- which(eligible & role == "test")
  for (i in list(tr, ca, te)) stopifnot(any(truth[i]), any(!truth[i]))
  path <- extend_path(cfg$lambda_count, cfg$lambda_ratio, extra6)
  fit <- glmnet(z[tr, , drop = FALSE], as.integer(truth[tr]), weights = weight[tr], family = "binomial",
                alpha = .1, nlambda = path$n, lambda.min.ratio = path$ratio)
  stopifnot(fit$jerr == 0)
  pred <- predict(fit, z[ca, , drop = FALSE], type = "response")
  cal <- unname(apply(pred, 2, function(p) ap(truth[ca], p)))
  steps <- pick_steps(cal, cfg$lambda_count)
  zte <- z[te, , drop = FALSE]
  one <- function(s) {
    score <- as.vector(predict(fit, zte, type = "response", s = fit$lambda[s]))
    v <- v2_score(list(cal = pred[, s], test = score), "elastic", truth[ca], truth[te])
    bybook <- within_books(truth[te], score, h[te])
    stopifnot(abs(auc(truth[te], score) - v$roc) < 1e-8, abs(ap(truth[te], score) - v$ap) < 1e-8)
    m <- data.frame(train_books = length(unique(h[tr])), train_pages = length(tr), train_pos = sum(truth[tr]),
                    cal_books = length(unique(h[ca])), cal_pages = length(ca), cal_pos = sum(truth[ca]),
                    test_books = length(unique(h[te])), pages = length(te), hits = sum(truth[te]),
                    prevalence = mean(truth[te]), both_books = unname(bybook[1]), book_auc = unname(bybook[2]),
                    features = ncol(z), lambda = fit$lambda[s], step = s, path = length(cal), cal_ap = cal[s],
                    nonzero = sum(fit$beta[, s] != 0), v)
    list(metrics = m, beta = setNames(as.numeric(fit$beta[, s]), colnames(z)), intercept = unname(fit$a0[s]),
         score = score)
  }
  c(lapply(steps, one), list(cal = cal))
}

#' Gather the tables for one penalty choice, in the layout of the original v6 results
#'
#' @param fits Named list of path6() results. Names are "mask target other".
#' @param pick "original" or "extended".
#' @param truth Logical matrix of the three labels on test pages.
#' @return List with `metrics`, `ranks`, `similarities` and `transfer`.
tables6 <- function(fits, pick, truth) {
  metrics <- ranks <- sims <- transfers <- list()
  for (key in names(fits)) {
    k <- strsplit(key, " ", fixed = TRUE)[[1]]
    info <- data.frame(target = k[2], other = if (length(k) > 2) k[3] else "", mask = k[1])
    f <- fits[[key]][[pick]]
    metrics[[key]] <- cbind(info, f$metrics)
    top <- leading(profile6(f$beta))
    if (nrow(top)) ranks[[key]] <- cbind(info, top)
    if (nzchar(info$other)) {
      reverse <- leading(profile6(-f$beta))
      if (nrow(reverse)) {
        ranks[[paste0(key, "-")]] <- data.frame(target = info$other, other = info$target, mask = info$mask, reverse)
      }
    }
  }
  shared <- lapply(setNames(terms6, terms6), function(t) fits[[paste("shared", t)]][[pick]])
  profiles <- lapply(shared, function(f) profile6(f$beta))
  for (p in pairs6) {
    sims[[paste(p, collapse = " ")]] <- data.frame(target = p[1], other = p[2],
                                                   compare6(profiles[[p[1]]], profiles[[p[2]]]))
  }
  for (t in terms6) for (b in setdiff(terms6, t)) for (scope in c("all", "source_absent")) {
    ok <- if (scope == "all") rep(TRUE, nrow(truth)) else !truth[, t]
    y <- truth[ok, b]
    p <- shared[[t]]$score[ok]
    own <- shared[[b]]$score[ok]
    transfers[[paste(t, b, scope)]] <- data.frame(source = t, target = b, scope = scope, pages = length(y),
      hits = sum(y), prevalence = mean(y), ap = ap(y, p), own_ap = ap(y, own), roc = auc(y, p), own_roc = auc(y, own))
  }
  combine <- function(v) do.call(rbind, unname(v))
  list(metrics = combine(metrics), ranks = combine(ranks), similarities = combine(sims), transfer = combine(transfers))
}

# Log odds in thousandths, stored as integers to keep the files small.
pack_score <- function(p) as.integer(round(1000 * qlogis(pmin(1 - 1e-9, pmax(1e-9, p)))))

refit_draw <- function(id) {
  year <- years[id %/% 15 + 1]
  frame <- frames[id %/% 5 %% 3 + 1]
  draw <- id %% 5 + 1
  dest <- sprintf("results/refit-%s-%s-%d.rds", year, frame, draw)
  if (file.exists(dest)) return(dest)
  d <- load_meta(year)
  m <- d$m[d$m$frame == frame & d$m$draw %in% c(0, draw), ]
  stopifnot(!anyDuplicated(m$bib), sum(m$role == "train") == 1500, sum(m$role == "calibrate") == 120,
            sum(m$role == "test") == 200)
  rows <- which(d$r$htid %in% m$htid)
  r <- d$r[rows, ]
  x <- read_x(d, rows)
  rm(d)
  gc()
  train <- r$role == "train"
  test <- r$role == "test"
  truth <- labels(r$mask)
  w <- ifelse(train & r$mask == 0, 16, 1)
  freq <- setNames(as.numeric(crossprod(x, w * train)), colnames(x))
  fits <- list()
  hidden <- list()
  used <- list()
  run <- function(z, key, target, eligible) {
    a <- path6(z, truth[, target], r$role, w, eligible, r$htid)
    s <- vapply(a[c("original", "extended")], function(v) v$metrics$step, 1)
    message(year, " ", frame, " ", draw, " ", key, " steps ", s[1], " -> ", s[2], " of ", length(a$cal), " test AP ",
            round(a$original$metrics$ap, 4), " -> ", round(a$extended$metrics$ap, 4))
    fits[[key]] <<- a
  }
  everyone <- rep(TRUE, nrow(r))
  for (mask in c("exact", "family")) for (t in terms6) {
    key <- paste(mask, t)
    hidden[[key]] <- hidden6(freq, t, mask)
    z <- transform6(x, freq, hidden[[key]])
    used[[key]] <- freq[colnames(z)]
    run(z, key, t, everyone)
    rm(z)
    gc()
  }
  hidden$shared <- terms6
  z <- transform6(x, freq, terms6)
  used$shared <- freq[colnames(z)]
  rm(x)
  gc()
  for (t in terms6) run(z, paste("shared", t), t, everyone)
  for (p in pairs6) run(z, paste("pair", p[1], p[2]), p[1], xor(truth[, p[1]], truth[, p[2]]))
  picks <- lapply(setNames(nm = c("original", "extended")), function(k) tables6(fits, k, truth[test, ]))
  # Full weights and page scores for the extended choice. Training counts restore the PPMI weighting.
  models <- lapply(fits, function(f) {
    b <- f$extended$beta
    list(beta = b[b != 0], intercept = f$extended$intercept, cal = f$cal, score = pack_score(f$extended$score))
  })
  pages <- r[test, c("htid", "seq", "mask")]
  dest_pages <- sprintf("results/pages-%s-%s.rds", year, frame)
  if (draw == 1) saveRDS(pages, dest_pages)
  ans <- c(list(year = year, frame = frame, draw = draw), picks,
           list(models = models, freq = used, hidden = hidden, test_pages = nrow(pages)))
  saveRDS(ans, paste0(dest, ".part"))
  stopifnot(file.rename(paste0(dest, ".part"), dest))
  dest
}
if (sys.nframe() == 0L) {
  paired(as.integer(commandArgs(TRUE)[1]), refit_draw)
  print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
}
