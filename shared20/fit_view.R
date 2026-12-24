# Map dense indices to the frozen v6-compatible draw indices.
source("v6/refit.R")
years <- setdiff(seq(1820, 2010, 10), years)
ids <- read.delim("state/fit.tsv")
stopifnot(all(years[ids$id %/% 15 + 1] == ids$year), all(frames[ids$id %/% 5 %% 3 + 1] == ids$frame),
          all(ids$id %% 5 + 1 == ids$draw))
# Reuse the same strict fits as the pilot.
source("shared20/mask.R")
paired(as.integer(commandArgs(TRUE)[2]), function(i) {
  id <- ids$id[i+1]
  refit_draw(id)
  gc()
  all_family(id)
})
