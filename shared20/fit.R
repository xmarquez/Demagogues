# Additional all-family models on the frozen v6 or new shared20 draws.
source("v6/refit.R")
pilot_years <- years
extension <- setdiff(seq(1820, 2010, 10), pilot_years)
args <- commandArgs(TRUE)
if (args[1] == "fit") years <- extension else stopifnot(args[1] == "pilot")
all_family <- function(id) {
  year <- years[id %/% 15 + 1]
  frame <- frames[id %/% 5 %% 3 + 1]
  draw <- id %% 5 + 1
  dest <- sprintf("results/strict-%s-%s-%d.rds", year, frame, draw)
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
  truth <- labels(r$mask)
  w <- ifelse(train & r$mask == 0, 16, 1)
  freq <- setNames(as.numeric(crossprod(x, w * train)), colnames(x))
  hidden <- unique(unlist(lapply(terms6, function(t) hidden6(freq, t, "family"))))
  z <- transform6(x, freq, hidden)
  stopifnot(!any(grepl(paste(families6, collapse = "|"), sub("_[^_]+$", "", colnames(z)))))
  rm(x)
  gc()
  fits <- lapply(terms6, function(t) {
    f <- path6(z, truth[, t], r$role, w, rep(TRUE, nrow(r)), r$htid)
    b <- f$extended$beta
    stopifnot(any(b > 0), f$extended$metrics$converged)
    message(year, " ", frame, " ", draw, " strict ", t, " step ", f$extended$metrics$step)
    list(beta = b[b != 0], metrics = f$extended$metrics, cal = f$cal)
  })
  names(fits) <- terms6
  ans <- list(year = year, frame = frame, draw = draw, hidden = hidden, models = fits)
  saveRDS(ans, paste0(dest, ".part"))
  stopifnot(file.rename(paste0(dest, ".part"), dest))
  dest
}
run20 <- function(id) {
  if (args[1] == "fit") refit_draw(id)
  gc()
  all_family(id)
}
paired(as.integer(args[2]), run20)
