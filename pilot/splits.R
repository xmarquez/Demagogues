# Matched diagnostic on the training pool only. Final test books stay sealed.
library(Matrix)
library(glmnet)
library(quanteda)
source("R/dfm_functions.R")
source("R/pilot_validation.R")
source("pilot/read.R")
year <- as.integer(commandArgs(TRUE)[1])
cfg <- yaml::read_yaml("pilot/config.yml")
draw <- read.delim("results/draw.tsv", colClasses = "character")
check_book_roles(draw)
d <- read_period(year, draw)
set.seed(cfg$seed + year)
books <- head(sample(draw$htid[draw$period == year & draw$role == "train"]), 1000)
i <- which(d$rows$htid %in% books & d$rows$tier <= 1)
x <- d$x[i, , drop = FALSE]
bib <- d$rows$bib[i]
y <- d$rows$tier[i] == 0
# The same pages receive out-of-fold scores under both protocols.
folds <- function(groups) {
  g <- unique(groups)
  sample(rep(1:4, length.out = length(g)))[match(groups, g)]
}
splits <- list(page = folds(seq_along(y)), book = folds(bib))
score <- function(protocol) {
  fold <- splits[[protocol]]
  do.call(rbind, lapply(1:4, function(k) {
    te <- fold == k
    tr <- !te
    overlap <- mean(bib[te] %in% bib[tr])
    if (protocol == "book") stopifnot(overlap == 0)
    vocab <- pilot_vocab(x[tr, ], cfg$vocabulary)
    counts <- x[tr, vocab]
    freq <- colSums(counts)
    weight <- function(a) as(dfm_ppmi_worker(a, freq/sum(freq), sum(freq)), "dgCMatrix")
    # Fixed regularization for a paired split comparison without tuning on folds.
    model <- glmnet(weight(counts), y[tr] * 1L, family = "binomial", lambda = .01, alpha = .5)
    pred <- as.numeric(predict(model, weight(x[te, vocab]), type = "response"))
    event <- factor(y[te], levels = c(FALSE, TRUE))
    data.frame(year, protocol, fold = k, pages = sum(te), overlap,
               roc = yardstick::roc_auc_vec(event, pred, event_level = "second"),
               ap = yardstick::average_precision_vec(event, pred, event_level = "second"))
  }))
}
out <- parallel::mclapply(names(splits), score, mc.cores = 2)
stopifnot(all(vapply(out, is.data.frame, logical(1))))
write.csv(do.call(rbind, out), paste0("results/splits-", year, ".csv"), row.names = FALSE)
