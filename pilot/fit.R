# A task owns one (decade, draw) with nested sample sizes and fixed book holdouts.
suppressPackageStartupMessages({
  library(Matrix)
  library(glmnet)
  library(quanteda)
  library(xgboost)
})
source("R/dfm_functions.R")
source("R/pilot_validation.R")
source("pilot/read.R")
cfg <- yaml::read_yaml("pilot/config.yml")
index <- as.integer(commandArgs(TRUE)[1])
followup <- "--followup" %in% commandArgs(TRUE)
year <- cfg$periods[1 + index %% length(cfg$periods)]
replicate_id <- 1L + index %/% length(cfg$periods)
stopifnot(is.finite(year), replicate_id <= cfg$repeats)
seed <- cfg$seed + 100 * index
draw <- read.delim("results/draw.tsv", colClasses = "character")
check_book_roles(draw)
d <- read_period(year, draw)
rows <- d$rows
stopifnot(!anyDuplicated(rows[c("htid", "seq")]))
truth <- rows$tier == 0
cal <- which(rows$role == "calibrate")
test <- which(rows$role == "test")
set.seed(seed)
pool <- sample(draw$htid[draw$role == "train" & draw$period == year])
out <- paste0(if (followup) "results/followup-" else "results/fit-", index)
message("year=", year, " rep=", replicate_id, " pool=", length(pool))
print(table(rows$role, truth))

fit_one <- function(cap, method) {
  started <- proc.time()[3]
  set.seed(seed + cap)
  books <- head(pool, cap)
  tr <- which(rows$htid %in% books & (rows$tier <= 1 | method %in% c("more_negatives","more_masked")))
  y <- truth[tr]
  x <- d$x[tr, , drop = FALSE]
  vocab <- pilot_vocab(x, cfg$vocabulary, method %in% c("masked","more_masked"))
  x <- x[, vocab, drop = FALSE]
  cv <- d$x[cal, vocab, drop = FALSE]
  te <- d$x[test, vocab, drop = FALSE]
  if (method == "binary") {
    x@x[] <- 1
    cv@x[] <- 1
    te@x[] <- 1
  } else if (method != "xgb" && method != "counts") {
    # Same training marginal for all three matrices.
    freq <- Matrix::colSums(x)
    weight <- function(z) {
      as(dfm_ppmi_worker(z, freq / sum(freq), sum(freq)), "dgCMatrix")
    }
    x <- weight(x)
    cv <- weight(cv)
    te <- weight(te)
  }

  if (method == "xgb") {
    train <- xgb.DMatrix(x, label = as.numeric(y), nthread = 2)
    validation <- xgb.DMatrix(cv, label = as.numeric(truth[cal]), nthread = 2)
    model <- xgb.train(list(objective = "binary:logistic", max_depth = 6, eta = .05,
                            subsample = .5, colsample_bytree = .5, lambda = .5,
                            eval_metric = "aucpr", nthread = 2, tree_method = "hist"),
                       train, nrounds = 180, evals = list(validation = validation),
                       early_stopping_rounds = 15, maximize = TRUE, verbose = 0)
    pc <- predict(model, validation)
    pt <- predict(model, te)
    selected <- which.max(attr(model, "evaluation_log")[[2]])
    gain <- xgb.importance(model = model, trees = seq_len(selected))
    weights <- setNames(gain$Gain, gain$Feature)
  } else {
    # Tune on independent calibration books, avoiding page-wise inner CV.
    model <- glmnet(x, as.integer(y), family = "binomial", alpha = if (method == "lasso") 1 else .5,
                    nlambda = 35, lambda.min.ratio = .04)
    probs <- predict(model, cv, type = "response")
    event <- factor(truth[cal], levels = c(FALSE, TRUE))
    # Trapezoidal PR AUC assigns an intercept-only path about .5 at low prevalence.
    scores <- apply(probs, 2, function(p) yardstick::average_precision_vec(event, p, event_level = "second"))
    best <- which.max(scores)
    selected <- model$lambda[best]
    pc <- probs[, best]
    pt <- as.vector(predict(model, te, s = selected, type = "response"))
    weights <- setNames(as.numeric(model$beta[, best]), vocab)
    if (method == "elastic" && cap == 1000L && replicate_id == 1L) {
      saveRDS(list(vocab = vocab, freq = freq, beta = weights, intercept = model$a0[best],
                   cal = pc, truth = truth[cal]), paste0("results/reader-", year, ".rds"))
    }
  }
  ranking <- head(sort(weights[weights > 0], decreasing = TRUE), 100)
  metrics <- pilot_metrics(truth[test], pt, truth[cal], pc)
  name <- paste(out, cap, method, sep = "-")
  write.csv(data.frame(word = names(ranking), weight = as.numeric(ranking)),
            paste0(name, "-terms.csv"), row.names = FALSE)
  write.csv(data.frame(year, replicate_id, cap, method, selected, train_vols = length(unique(rows$htid[tr])),
                       train_pages = length(tr), test_vols = length(unique(rows$htid[test])),
                       cal_vols = length(unique(rows$htid[cal])), metrics,
                       elapsed = unname(proc.time()[3] - started)),
            paste0(name, ".csv"), row.names = FALSE)
  message(name, " PR=", round(metrics$pr, 4), " F1=", round(metrics$f1, 4))
  TRUE
}

caps <- cfg$caps[cfg$caps <= length(pool)]
if (followup) caps <- max(caps)
for (cap in caps) {
  variants <- c("elastic", "lasso")
  if (cap == 1000) variants <- c(variants, "more_negatives", "masked", "binary", "counts")
  if (followup) variants <- c("more_negatives", "more_masked")
  finished <- parallel::mclapply(variants, function(m) fit_one(cap, m), mc.cores = 2L,
                                 mc.preschedule = FALSE)
  stopifnot(all(vapply(finished, isTRUE, logical(1))))
  if (!followup) fit_one(cap, "xgb")
}
print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
