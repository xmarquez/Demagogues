# Refit the published readers of democracy, liberty and freedom with each word's family hidden.
# Usage, in the project container on Rapoi: Rscript --vanilla families/fit.R MODE BATCH TASK
#
#   linear, tree                    the refits, two draws per task
#   linear-control, tree-control    the same code with nothing extra hidden, to compare with the published results
#   linear-long                     the elastic net's longest search, for the decades that need it (see README.md)
#
# The inputs are the saved draws of v4 (democracy) and v5 (liberty, freedom), only read. Everything else about the models
# stays the same. A hidden word is dropped from the 30,000 and not replaced.
args <- commandArgs(TRUE)
mode <- args[1]
items <- readLines(file.path("state", args[2], "items"))
id <- as.integer(args[3])
.libPaths(c(normalizePath("lib-candidate"), .libPaths()))
suppressPackageStartupMessages(library(Matrix))
for (f in c("R/pilot_validation.R", "pilot/read.R", "v2/model.R", "R/dfm_functions.R", "v3/methods.R", "penalty/common.R",
            "families/words.R")) source(f)
cfg <- yaml::read_yaml("config/runs/democracy_v2.yml")$v2
kind <- sub("-.*$", "", mode)
stopifnot(mode %in% c("linear", "tree", "linear-control", "tree-control", "linear-long"))
source(paste0("v4/", kind, ".R"))

load_input <- function(item, i) {
  term <- sub("-.*", "", item)
  year <- as.integer(sub(".*-", "", item))
  d <- readRDS(if (term == "democracy") sprintf("v4root/checks/draw-%03d.rds", (year - 1700L) %/% 10L * 5L + i - 1L) else
    sprintf("v5root/checks/%s/%d.rds", item, i))
  stopifnot(d$year == year, d$draw == i, is.null(d$target) || d$target == term)
  v <- seq_len(min(30000L, ncol(d$x)))
  if (!endsWith(mode, "-control")) v <- v[!in_family(colnames(d$x)[v], term)]
  for (m in c("x", "ca", "te")) d[[m]] <- d[[m]][, v, drop = FALSE]
  d$target <- term
  d
}
# Replace the elastic net in `out` with the choice from a longer search that must contain the earlier one.
replace_elastic <- function(out, long, n, before) {
  stopifnot(isTRUE(all.equal(max(long$cal[seq_len(min(n, length(long$cal)))]), before, tolerance = 1e-6, check.attributes = FALSE)))
  best <- long$picks[long$picks$pick == "extended", ]
  e <- which(out$metrics$tag == "elastic")
  same <- setdiff(intersect(names(out$metrics), names(best)), "step")
  out$metrics[e, same] <- best[same]
  out$metrics$step[e] <- best$lambda
  out$weights$elastic <- long$beta$extended
  out$path <- long$picks
  out
}
run <- function(j) {
  item <- items[j %/% 5 + 1]
  i <- j %% 5 + 1
  dir.create(file.path("results", item), recursive = TRUE, showWarnings = FALSE)
  dest <- sprintf("results/%s/%s-%d.rds", item, mode, i)
  if (file.exists(dest)) return(dest)
  d <- load_input(item, i)
  search <- function(extra) elastic_path(d$x, d$y, d$ca, d$te, d$cy, d$ty, .1, extra = extra)
  if (mode == "linear-long") {
    out <- readRDS(sprintf("results/%s/linear-%d.rds", item, i))
    before <- out$path[out$path$pick == "extended", ]
    out <- replace_elastic(out, search(110L), before$path, before$cal_ap)
  } else {
    seed <- d$year * 100L + d$draw + 731L
    set.seed(seed)
    out <- fit_draw(d, seed)
    if (kind == "linear") {
      out$first <- list(metrics = out$metrics[out$metrics$tag == "elastic", ], weights = out$weights$elastic)
      out <- replace_elastic(out, search(30L), 35L, out$first$metrics$cal_ap)
    }
    out$metrics <- data.frame(target = d$target, out$metrics)
    out$features <- ncol(d$x)
  }
  saveRDS(out, paste0(dest, ".part"), compress = FALSE)
  stopifnot(file.rename(paste0(dest, ".part"), dest))
  dest
}
index <- 2 * id + 0:1
done <- parallel::mclapply(index[index < 5 * length(items)], run, mc.cores = 2L, mc.preschedule = FALSE)
bad <- !vapply(done, function(x) is.character(x) && !inherits(x, "try-error") && file.exists(x), logical(1))
if (any(bad)) stop(paste(unlist(done[bad]), collapse = "\n"))
print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
