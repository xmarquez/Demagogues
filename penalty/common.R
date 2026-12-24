# Shared pieces of the extended-penalty check. See penalty/README.md.
#
# glmnet tries its penalties from strong to weak. Keeping the original spacing and
# adding steps at the weak end makes the first steps identical to the original
# search, so one fit gives both the published choice and the extended choice.

#' Lengthen a penalty path without moving its original steps
#'
#' @param n Number of penalties in the original search.
#' @param ratio Smallest original penalty as a fraction of the largest.
#' @param extra Number of weaker penalties to add.
#' @return List with the new `n` and `ratio` for glmnet().
extend_path <- function(n, ratio, extra) {
  stopifnot(n > 1, ratio > 0, ratio < 1, extra >= 0)
  list(n = n + extra, ratio = ratio^((n + extra - 1) / (n - 1)))
}

#' Pick the best step within the original search and within the whole path
#'
#' @param cal Calibration average precision at each step.
#' @param n Number of penalties in the original search.
#' @return Named integer vector with elements `original` and `extended`.
pick_steps <- function(cal, n) {
  stopifnot(length(cal) > 0, all(is.finite(cal)))
  cal <- unname(cal)
  c(original = which.max(head(cal, n)), extended = which.max(cal))
}

#' Refit one elastic net on a longer path and score both choices
#'
#' The weighting, model and scoring match v2_elastic() and v2_score().
#'
#' @param x,ca,te Training, calibration and test count matrices, same columns.
#' @param y,cy,ty Logical labels for the same pages.
#' @param alpha Elastic-net mixing value.
#' @param n,ratio Original search settings.
#' @param extra Number of weaker penalties to add.
#' @return List with `picks` (one row per choice), the calibration path and the
#'   nonzero coefficients for each choice.
elastic_path <- function(x, y, ca, te, cy, ty, alpha, n = 35L, ratio = .04, extra = 30L) {
  stopifnot(identical(colnames(x), colnames(ca)), identical(colnames(x), colnames(te)))
  freq <- Matrix::colSums(x)
  weight <- function(z) as(dfm_ppmi_worker(z, freq / sum(freq), sum(freq)), "dgCMatrix")
  path <- extend_path(n, ratio, extra)
  model <- glmnet::glmnet(weight(x), as.integer(y), family = "binomial", alpha = alpha,
                          nlambda = path$n, lambda.min.ratio = path$ratio)
  pred <- predict(model, weight(ca), type = "response")
  event <- factor(cy, levels = c(FALSE, TRUE))
  cal <- unname(apply(pred, 2, function(p) yardstick::average_precision_vec(event, p, event_level = "second")))
  steps <- pick_steps(cal, n)
  wte <- weight(te)
  picks <- do.call(rbind, lapply(names(steps), function(k) {
    s <- steps[[k]]
    test <- as.vector(predict(model, wte, s = model$lambda[s], type = "response"))
    data.frame(pick = k, step = s, path = length(cal), lambda = model$lambda[s], cal_ap = cal[s],
               code = model$jerr, nonzero = sum(model$beta[, s] != 0),
               v2_score(list(cal = pred[, s], test = test), "elastic", cy, ty))
  }))
  beta <- lapply(steps, function(s) {
    b <- setNames(as.numeric(model$beta[, s]), colnames(x))
    b[b != 0]
  })
  list(picks = picks, cal = cal, lambdas = model$lambda, beta = beta)
}
