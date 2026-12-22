# Usage on Rapoi: Rscript penalty/run.R STUDY TASK. Reads the frozen study folders
# through the links v2root, v3root, v4root and v5root. Writes only to results/.
args <- commandArgs(TRUE)
study <- args[1]
id <- as.integer(args[2])
suppressPackageStartupMessages({
  library(Matrix)
  library(quanteda)
  library(glmnet)
})
source("v2root/R/pilot_validation.R")
source("v2root/R/dfm_functions.R")
source("v2root/pilot/read.R")
source("v2root/v2/model.R")
source("v2root/v2/fit.R")
source("v3root/v3/methods.R")
source("penalty/common.R")
home <- normalizePath(".")
save_ok <- function(x, name) {
  path <- file.path(home, "results", paste0(name, ".rds"))
  saveRDS(x, paste0(path, ".part"))
  stopifnot(file.rename(paste0(path, ".part"), path))
  path
}
done <- function(name) file.exists(file.path(home, "results", paste0(name, ".rds")))
pair <- function(index, f) {
  z <- parallel::mclapply(index, f, mc.cores = 2L, mc.preschedule = FALSE)
  for (v in z) {
    if (is.null(v)) stop("Missing result")
    if (inherits(v, "try-error")) stop(as.character(v))
  }
  invisible(z)
}
log_fit <- function(name, fit) {
  p <- fit$picks
  message(name, " steps ", p$step[1], " -> ", p$step[2], " of ", p$path[1],
          " test AP ", round(p$ap[1], 4), " -> ", round(p$ap[2], 4))
}
# Refit every setting for one saved training draw.
refit <- function(d, name, settings) {
  one <- function(alpha, mask) {
    v <- colnames(d$x)
    if (mask) v <- v[!startsWith(v, "democra")]
    v <- head(v, 30000L)
    fit <- elastic_path(d$x[, v, drop = FALSE], d$y, d$ca[, v, drop = FALSE], d$te[, v, drop = FALSE],
                        d$cy, d$ty, alpha)
    log_fit(paste(name, alpha, mask), fit)
    c(list(info = data.frame(study, name, year = d$year, draw = d$draw, alpha, mask)), fit)
  }
  save_ok(Map(one, settings$alpha, settings$mask), name)
}
if (study == "democracy") {
  # Alpha .1 is the v4 reader. Alpha .5 with and without the word family is v2.
  pair(2L * id + 0:1, function(j) {
    name <- sprintf("democracy-%03d", j)
    if (done(name)) return(name)
    d <- readRDS(sprintf("v4root/checks/draw-%03d.rds", j))
    stopifnot(d$year == 1700 + 10 * (j %/% 5), d$draw == j %% 5 + 1)
    refit(d, name, data.frame(alpha = c(.1, .5, .5), mask = c(FALSE, FALSE, TRUE)))
  })
} else if (study == "tuning") {
  pair(2L * id + 0:1, function(j) {
    year <- c(1860L, 1900L, 1920L, 1940L, 1970L, 1990L)[j %/% 5 + 1]
    draw <- j %% 5 + 1
    name <- sprintf("tuning-%d-%d", year, draw)
    if (done(name)) return(name)
    d <- readRDS(sprintf("v3root/checks/input-%d-%d.rds", year, draw))
    stopifnot(d$year == year, d$draw == draw)
    refit(d, name, data.frame(alpha = c(.1, .5, .9), mask = FALSE))
  })
} else if (study == "concepts") {
  items <- as.vector(outer(seq(1700, 2010, 10), c("liberty", "freedom"), function(y, t) paste(t, y, sep = "-")))
  pair(2L * id + 0:1, function(j) {
    item <- items[j %/% 5 + 1]
    draw <- j %% 5 + 1
    name <- sprintf("concepts-%s-%d", item, draw)
    if (done(name)) return(name)
    d <- readRDS(sprintf("v5root/checks/%s/%d.rds", item, draw))
    stopifnot(paste(d$target, d$year, sep = "-") == item, d$draw == draw)
    refit(d, name, data.frame(alpha = .1, mask = FALSE))
  })
} else if (study == "control") {
  # Ten disjoint training sets per decade, the within-decade yardstick in v2.
  year <- seq(1850L, 2010L, 10L)[id + 1L]
  cfg <- yaml::read_yaml("v2root/config/runs/democracy_v2.yml")$v2
  old <- setwd("v2root")
  d <- v2_load(year, v2_files(year, cfg), cfg)
  if (year %in% cfg$anchors) {
    m <- read.delim(file.path(home, "state/disjoint.tsv"), colClasses = "character")
    m <- m[m$period == year, ]
    sets <- unname(split(m$htid, as.integer(m$rep)))
  } else {
    sets <- readRDS(sprintf("results/control-%d.rds", year))$ids
  }
  setwd(old)
  stopifnot(length(sets) == 10, all(lengths(sets) == 3000), all(unlist(sets) %in% d$draw$htid[d$draw$role == "train"]))
  truth <- d$rows$tier == 0
  ca <- which(d$rows$role == "calibrate")
  te <- which(d$rows$role == "test")
  gc()
  pair(1:10, function(i) {
    name <- sprintf("control-%d-%02d", year, i)
    if (done(name)) return(name)
    tr <- which(d$rows$htid %in% sets[[i]])
    x <- d$x[tr, , drop = FALSE]
    v <- pilot_vocab(x, 30000L)
    fit <- elastic_path(x[, v, drop = FALSE], truth[tr], d$x[ca, v, drop = FALSE], d$x[te, v, drop = FALSE],
                        truth[ca], truth[te], .5)
    log_fit(name, fit)
    save_ok(list(c(list(info = data.frame(study, name, year, draw = i, alpha = .5, mask = FALSE)), fit)), name)
  })
} else if (study %in% c("context", "masked")) {
  source("penalty/conditional.R")
} else {
  stop("Unknown study ", study)
}
print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
