# Search weaker elastic-net penalties where the 65-value search chose its last value.
# Usage, in the project container on Rapoi: Rscript --vanilla authority/longer.R BATCH TASK
#
# state/longer/items lists the decades in which any fit did so. In some draws a better value lay far beyond the first good
# one, so state/thin/items adds every other decade with fewer than 3,000 training books. Each task takes one decade, with related words visible or
# hidden, and refits all five draws with 80 more values at the same spacing (145 in all). glmnet will not go below a
# millionth of the largest penalty, which is where 146 values would end. Only the calibration books decide. The earlier
# fits are kept. The new ones go beside them as linear-long-DRAW.rds, and authority/tables.R prefers those.
args <- commandArgs(TRUE)
items <- readLines(file.path("state", args[1], "items"))
.libPaths(c(normalizePath("lib-candidate"), .libPaths()))
suppressPackageStartupMessages(library(Matrix))
for (f in c("R/pilot_validation.R", "pilot/read.R", "v2/model.R", "R/dfm_functions.R", "v3/methods.R", "penalty/common.R")) source(f)
cfg <- yaml::read_yaml("config/runs/democracy_v2.yml")$v2
jobs <- expand.grid(suffix = c("", "-family"), item = items, stringsAsFactors = FALSE)
job <- jobs[as.integer(args[2]) + 1, ]
done <- parallel::mclapply(1:5, function(i) {
  dest <- sprintf("results/%s/linear-long%s-%d.rds", job$item, job$suffix, i)
  if (file.exists(dest)) return(dest)
  out <- readRDS(sprintf("results/%s/linear%s-%d.rds", job$item, job$suffix, i))
  d <- readRDS(sprintf("checks/%s/%d.rds", job$item, i))
  if (job$suffix != "") {
    keep <- !startsWith(colnames(d$x), "authorit")
    for (m in c("x", "ca", "te")) d[[m]] <- d[[m]][, keep, drop = FALSE]
  }
  long <- elastic_path(d$x, d$y, d$ca, d$te, d$cy, d$ty, .1, extra = 110L)
  before <- out$path[out$path$pick == "extended", ]
  best <- long$picks[long$picks$pick == "extended", ]
  # The longer search must repeat the earlier one before adding to it
  stopifnot(isTRUE(all.equal(max(long$cal[seq_len(before$path)]), before$cal_ap, tolerance = 1e-6, check.attributes = FALSE)))
  e <- which(out$metrics$tag == "elastic")
  same <- setdiff(intersect(names(out$metrics), names(best)), "step")
  out$metrics[e, same] <- best[same]
  out$metrics$step[e] <- best$lambda
  out$weights$elastic <- long$beta$extended
  out$path <- long$picks
  saveRDS(out, paste0(dest, ".part"), compress = FALSE)
  stopifnot(file.rename(paste0(dest, ".part"), dest))
  cat(job$item, job$suffix, i, "values", best$path, "chosen", before$step, "->", best$step, "calibration", signif(before$cal_ap, 3), "->",
      signif(best$cal_ap, 3), "test", signif(before$ap, 3), "->", signif(best$ap, 3), "\n")
  dest
}, mc.cores = 2L, mc.preschedule = FALSE)
bad <- !vapply(done, function(x) is.character(x) && !inherits(x, "try-error") && file.exists(x), logical(1))
if (any(bad)) stop(paste(unlist(done[bad]), collapse = "\n"))
