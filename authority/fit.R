# Fit the four readers. Usage: fit.R MODE BATCH TASK, in the project container on Rapoi. Finished fits are skipped.
#
#   prepare          one word and decade: five training draws, saved in checks/
#   linear, tree     two draws. The models are v4's, unchanged. The elastic net then uses the longer penalty search.
#   linear-family, tree-family    the same, with every word that starts with "authorit" hidden as well
args <- commandArgs(TRUE)
mode <- args[1]
items <- readLines(file.path("state", args[2], "items"))
id <- as.integer(args[3])
.libPaths(c(normalizePath("lib-candidate"), .libPaths()))
suppressPackageStartupMessages(library(Matrix))
for (f in c("R/pilot_validation.R", "pilot/read.R", "v2/model.R", "R/dfm_functions.R", "v3/methods.R", "penalty/common.R")) source(f)
cfg <- yaml::read_yaml("config/runs/democracy_v2.yml")$v2

save_result <- function(x, path) {
  saveRDS(x, paste0(path, ".part"), compress = FALSE)
  stopifnot(file.rename(paste0(path, ".part"), path))
  path
}
paired <- function(index, fn) {
  done <- parallel::mclapply(index, fn, mc.cores = 2L, mc.preschedule = FALSE)
  bad <- !vapply(done, function(x) is.character(x) && !inherits(x, "try-error") && file.exists(x), logical(1))
  if (any(bad)) stop(paste(unlist(done[bad]), collapse = "\n"))
}
input <- function(item, i) sprintf("checks/%s/%d.rds", item, i)

# As prepare() in v5/run.R
prepare <- function(item) {
  design <- function(name) read.delim(file.path("design", item, paste0(name, ".tsv")), colClasses = "character")
  plan <- design("plan")
  year <- as.integer(plan$year)
  term <- plan$term
  a <- design("draw")
  m <- design("members")
  check_book_roles(a)
  stopifnot(item == paste(term, year, sep = "-"), !anyDuplicated(m[c("rep", "bib")]), all(table(m$rep) == as.integer(plan$cap)),
            setequal(m$htid, a$htid[a$role == "train"]), all(m$bib == a$bib[match(m$htid, a$htid)]), all(a$period == year))
  path <- file.path("results", item)
  stopifnot(file.exists(file.path(path, "ready")))
  audit <- do.call(rbind, lapply(seq_len(as.integer(plan$shards)) - 1L, function(s)
    read.delim(file.path(path, "results", sprintf("shard-%02d-%d.tsv", s, year)), header = FALSE,
               col.names = c("htid", "eligible", "positive", "emitted"), colClasses = c("character", rep("integer", 3)))))
  old <- setwd(path)
  d <- read_period(year, a)
  setwd(old)
  stopifnot(!anyDuplicated(audit$htid), setequal(audit$htid, a$htid),
            identical(tabulate(match(d$rows$htid, audit$htid), nrow(audit)), audit$emitted),
            !anyDuplicated(d$rows[c("htid", "seq")]), !any(startsWith(colnames(d$x), paste0(term, "_"))))
  ca <- which(d$rows$role == "calibrate")
  te <- which(d$rows$role == "test")
  truth <- d$rows$tier == 0
  dir.create(file.path("checks", item), recursive = TRUE, showWarnings = FALSE)
  gc()
  paired(1:5, function(i) {
    tr <- which(d$rows$htid %in% m$htid[m$rep == i])
    stopifnot(all(d$rows$role[tr] == "train"), !any(d$rows$bib[tr] %in% d$rows$bib[c(ca, te)]))
    x <- d$x[tr, , drop = FALSE]
    v <- pilot_vocab(x, 30000, target = term)
    z <- list(year = year, draw = i, target = term, cap = as.integer(plan$cap), x = x[, v, drop = FALSE], y = truth[tr],
              ca = d$x[ca, v, drop = FALSE], cy = truth[ca], te = d$x[te, v, drop = FALSE], ty = truth[te],
              test_books = length(unique(d$rows$htid[te])),
              sample = data.frame(contributing = length(unique(d$rows$htid[tr])), train_pages = length(tr), train_pos = sum(truth[tr]),
                                  cal_pages = length(ca), cal_pos = sum(truth[ca]), features = length(v),
                                  eligible_pages = sum(audit$eligible), eligible_pos = sum(audit$positive), emitted = sum(audit$emitted)))
    stopifnot(length(v) > 1, all(vapply(z[c("y", "cy", "ty")], function(y) any(y) && any(!y), logical(1))))
    save_result(z, input(item, i))
  })
}

# Keep the first search's result beside the longer one, and stop if the longer one doesn't contain it.
lengthen <- function(out, d) {
  long <- elastic_path(d$x, d$y, d$ca, d$te, d$cy, d$ty, .1)
  first <- out$metrics[out$metrics$tag == "elastic", ]
  stopifnot(isTRUE(all.equal(long$picks$ap[1], first$ap, tolerance = 1e-6)))
  out$first <- list(metrics = first, weights = out$weights$elastic)
  best <- long$picks[long$picks$pick == "extended", ]
  best$step <- NULL
  same <- intersect(names(first), names(best))
  first[same] <- best[same]
  first$step <- best$lambda
  out$metrics[out$metrics$tag == "elastic", ] <- first
  out$weights$elastic <- long$beta$extended
  out$path <- long$picks
  out
}

if (mode == "prepare") {
  item <- items[id + 1]
  if (!all(file.exists(input(item, 1:5)))) prepare(item)
} else {
  kind <- sub("-family$", "", mode)
  stopifnot(kind %in% c("linear", "tree"))
  source(paste0("v4/", kind, ".R"))
  index <- 2 * id + 0:1
  paired(index[index < 5 * length(items)], function(j) {
    item <- items[j %/% 5 + 1]
    i <- j %% 5 + 1
    dest <- sprintf("results/%s/%s-%d.rds", item, mode, i)
    if (file.exists(dest)) return(dest)
    d <- readRDS(input(item, i))
    stopifnot(item == paste(d$target, d$year, sep = "-"), d$draw == i)
    if (kind != mode) {
      keep <- !startsWith(colnames(d$x), "authorit")
      for (m in c("x", "ca", "te")) d[[m]] <- d[[m]][, keep, drop = FALSE]
    }
    seed <- d$year * 100L + d$draw + 731L
    set.seed(seed)
    out <- fit_draw(d, seed)
    if (kind == "linear") out <- lengthen(out, d)
    out$metrics <- data.frame(target = d$target, out$metrics)
    out$sample <- d$sample
    save_result(out, dest)
  })
}
print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
