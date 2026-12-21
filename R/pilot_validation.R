#' Check that whole books are reserved across all evaluation decades
#'
#' @param draw Data frame with one row per volume, htid, bib and role.
#' @return The validated draw, invisibly. Stops on leakage or missing keys.
check_book_roles <- function(draw) {
  keys <- draw[c("htid", "bib", "role")]
  stopifnot(!anyNA(keys), all(nzchar(keys$bib)), all(nzchar(keys$htid)),
            !anyDuplicated(keys$htid),
            setequal(unique(keys$role), c("train", "calibrate", "test")),
            !anyDuplicated(unique(keys[c("bib", "role")])$bib))
  invisible(draw)
}

#' Choose the largest F1-maximizing cutoff on held-out calibration books
#'
#' @param truth Logical event indicator with both classes.
#' @param score Finite numeric score, higher for positive pages.
#' @return A scalar threshold for predictions made with score >= threshold.
pilot_cutoff <- function(truth, score) {
  stopifnot(is.logical(truth), !anyNA(truth), length(truth) == length(score),
            all(is.finite(score)), any(truth), any(!truth))
  ord <- order(score, decreasing = TRUE)
  ends <- which(!duplicated(score[ord], fromLast = TRUE))
  f1 <- 2 * cumsum(truth[ord])[ends] / (ends + sum(truth))
  score[ord][ends[which.max(f1)]]
}

#' Evaluate a score on independent books with a frozen calibration mapping
#'
#' @param truth Logical true labels from test books.
#' @param score Raw response probabilities for test pages.
#' @param cal_truth Logical true labels from separate calibration books.
#' @param cal_score Raw response probabilities on calibration pages.
#' @return One-row data frame of ranking, calibration and threshold metrics.
pilot_metrics <- function(truth, score, cal_truth, cal_score) {
  cutoff <- pilot_cutoff(cal_truth, cal_score)
  stopifnot(is.logical(truth), !anyNA(truth), length(truth) == length(score),
            all(is.finite(score)), any(truth), any(!truth))
  logits <- function(p) qlogis(pmin(1 - 1e-7, pmax(1e-7, p)))
  calibration <- glm(y ~ x, data = data.frame(y = cal_truth, x = logits(cal_score)),
                     family = binomial())
  probability <- predict(calibration, data.frame(x = logits(score)), type = "response")
  stopifnot(all(is.finite(probability)))
  event <- factor(truth, levels = c(FALSE, TRUE))
  predicted <- score >= cutoff
  tp <- sum(truth & predicted)
  loss <- function(p) -mean(log(pmax(1e-15, ifelse(truth, p, 1 - p))))
  data.frame(pages = length(score), positives = sum(truth), prevalence = mean(truth),
             roc = yardstick::roc_auc_vec(event, score, event_level = "second"),
             pr = yardstick::pr_auc_vec(event, score, event_level = "second"),
             ap = yardstick::average_precision_vec(event, score, event_level = "second"),
             raw_loss = loss(score), loss = loss(probability),
             brier = mean((probability - truth)^2), cutoff = cutoff,
             precision = if (any(predicted)) tp / sum(predicted) else NA_real_,
             recall = tp / sum(truth), f1 = 2 * tp / (sum(predicted) + sum(truth)),
             f1_half = 2 * sum(truth & score >= .5) / (sum(score >= .5) + sum(truth)),
             accuracy = mean(predicted == truth))
}

#' Choose a pilot vocabulary without observing the assessment data
#'
#' @param train Sparse page-by-token count matrix with POS-tagged column names.
#' @param n Maximum predictor count.
#' @param mask If TRUE also remove the democracy word family.
#' @param target Lowercase spelling excluded at every POS. Family masking
#'   is defined only for democracy.
#' @return Predictor names ordered by training frequency and then token.
pilot_vocab <- function(train, n, mask = FALSE, target = "democracy") {
  stopifnot(length(target) == 1L, nzchar(target), !mask || target == "democracy")
  count <- Matrix::colSums(train)
  keep <- count > 0 & !startsWith(names(count), paste0(target, "_"))
  if (mask) keep <- keep & !grepl("^democra", names(count))
  count <- count[keep]
  head(names(count)[order(-count, names(count), method = "radix")], n)
}
