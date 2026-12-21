# Score readers from each source decade on the same unseen books in a destination.
library(Matrix)
library(quanteda)
source("pilot/read.R")
source("R/dfm_functions.R")
source("R/pilot_validation.R")
cfg <- yaml::read_yaml("pilot/config.yml")
year <- as.integer(commandArgs(TRUE)[1])
draw <- read.delim("results/draw.tsv", colClasses = "character")
check_book_roles(draw)
d <- read_period(year, draw)
rows <- d$rows

transfer <- function() {
  te <- rows$role == "test"
  held <- d$x[te, , drop = FALSE]
  scores <- lapply(cfg$periods, function(from) {
    reader <- readRDS(paste0("results/reader-", from, ".rds"))
    ref <- reader$freq
    z <- align_test(held, reader$vocab)
    stopifnot(identical(colnames(z), names(ref)), identical(colnames(z), names(reader$beta)))
    z <- dfm_ppmi_worker(z, ref / sum(ref), sum(ref))
    p <- plogis(as.numeric(z %*% reader$beta) + reader$intercept)
    data.frame(from, to = year, pilot_metrics(rows$tier[te] == 0, p, reader$truth, reader$cal))
  })
  write.csv(do.call(rbind, scores), paste0("results/transfer-",year,".csv"), row.names = FALSE)
  TRUE
}

# For each training book, subtract matched negative-page frequencies from
# positive-page frequencies. The cluster unit is a volume, not a page.
cluster_usage <- function() {
  set.seed(cfg$seed + year)
  b <- rows$htid[rows$role == "train" & rows$tier == 0]
  ids <- names(which(table(b) >= 2L))
  ids <- intersect(ids, rows$htid[rows$tier == 1])
  use <- which(rows$htid %in% ids & rows$tier <= 1)
  x <- d$x[use, , drop = FALSE]
  idx <- match(rows$htid[use], ids)
  positive <- rows$tier[use] == 0
  grouped <- function(take) {
    z <- sparseMatrix(i = idx[take], j = which(take), x = 1, dims = c(length(ids), length(use))) %*% x
    Diagonal(x = 1 / pmax(1, rowSums(z))) %*% z
  }
  pos <- grouped(positive)
  neg <- grouped(!positive)
  hits <- colSums(pos > 0)
  keep <- which(hits >= max(10, ceiling(.02 * length(ids))) & !grepl("^democra", colnames(x)))
  keep <- head(keep[order(-hits[keep])], 5000)
  contrasts <- (pos - neg)[, keep, drop = FALSE]
  terms <- colnames(x)[keep]
  norm <- function(z) Diagonal(x = 1 / pmax(1e-12, sqrt(rowSums(z^2)))) %*% z
  z <- norm(contrasts %*% Diagonal(x = log(length(ids) / hits[keep])))
  sv <- irlba::irlba(z, nv = 25, maxit = 1000)
  scores <- as.matrix(norm(sv$u %*% diag(sv$d)))
  runs <- replicate(8, kmeans(scores, centers = 5, iter.max = 100, nstart = 5), simplify = FALSE)
  best <- runs[[which.min(vapply(runs, function(k) k$tot.withinss, numeric(1)))]]
  agreement <- combn(seq_along(runs), 2, function(pair) {
    tab <- table(runs[[pair[1]]]$cluster, runs[[pair[2]]]$cluster)
    a <- sum(choose(rowSums(tab), 2))
    b <- sum(choose(colSums(tab), 2))
    chance <- a * b / choose(sum(tab), 2)
    (sum(choose(tab, 2)) - chance) / ((a + b) / 2 - chance)
  })
  result <- lapply(1:5, function(k) {
    members <- best$cluster == k
    delta <- colMeans(z[members, , drop = FALSE]) - colMeans(z[!members, , drop = FALSE])
    data.frame(year, k, volumes = sum(members), median_ari = median(agreement),
               terms = paste(terms[head(order(-delta), 12)], collapse = " "))
  })
  write.csv(do.call(rbind, result), paste0("results/clusters-", year, ".csv"), row.names = FALSE)
  write.csv(data.frame(htid = ids, year, k = best$cluster),
            paste0("results/members-", year, ".csv"), row.names = FALSE)
  TRUE
}
tasks <- parallel::mclapply(list(transfer, cluster_usage), function(f) f(), mc.cores = 2)
stopifnot(all(vapply(tasks, isTRUE, logical(1))))
