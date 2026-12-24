# Rank the -ism words among themselves, the way nouns, adjectives and verbs already are.
# Usage: Rscript isms/tables.R (about a minute). Nothing is refitted.
#
# The published tables keep only the top 50 words of each type, so this goes back to the full weights of the same
# models: v4 (democracy) and v5 (liberty, freedom) for the SVM, naive Bayes and XGBoost, and the longer penalty search
# for the elastic net. As in config/pipeline.yml, an -ism is any word ending in "ism" under any part of speech. That
# includes words like "baptism" and "prism", and leaves out plurals. `mass` is a word's share of the weight on -isms.
#
# Before writing anything, the script rebuilds every published top 50 from the same files and stops if one differs.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
out <- "data/isms_20261222"
dir.create(out, showWarnings = FALSE)

rank_target <- function(target) {
  suppressPackageStartupMessages(library(dplyr))
  source("v4/rank.R", local = TRUE)
  fits <- "exports/penalty-20261222/results"
  study <- if (target == "democracy") "democracy" else paste0("concepts-", target)
  elastic <- lapply(list.files(fits, paste0("^", study, "-.*[.]rds$"), full.names = TRUE), \(f) readRDS(f)[[1]])
  names(elastic) <- vapply(elastic, \(f) paste(f$info$year, f$info$draw), "")
  stopifnot(length(elastic) == 160, !anyDuplicated(names(elastic)))
  runs <- expand.grid(draw = 1:5, year = seq(1700, 2010, 10))
  bind_rows(lapply(seq_len(nrow(runs)), function(i) {
    year <- runs$year[i]
    draw <- runs$draw[i]
    read <- function(kind) {
      x <- readRDS(if (target == "democracy") sprintf("exports/v4-20261221/results/%s-%03d.rds", kind, i - 1) else
        sprintf("exports/v5-20261221/results/%s-%d/%s-%d.rds", target, year, kind, draw))
      stopifnot(x$metrics$year == year, x$metrics$draw == draw)
      x$weights
    }
    w <- c(read("linear")[c("svm", "bayes")], read("tree")["tree"],
           list(elastic = elastic[[paste(year, draw)]]$beta$extended))
    bind_rows(lapply(names(w), function(tag) {
      isms <- ranked(w[[tag]][grepl("ism_[^_]+$", names(w[[tag]]))], target = target)
      rows <- bind_rows(filter(ranked(w[[tag]], target = target), pos == "all"),
                        if (!is.null(isms)) filter(isms, pos == "all") |> mutate(pos = "ism"))
      data.frame(target = target, year = year, draw = draw, tag = tag, rows, row.names = NULL)
    }))
  }))
}
cluster <- parallel::makeCluster(3)
all <- bind_rows(parallel::parLapply(cluster, c("democracy", "freedom", "liberty"), rank_target))
parallel::stopCluster(cluster)

in_order <- \(x) arrange(x, target, year, draw, tag, rank)
published <- read.csv("data/corrected_20261222/rankings.csv", fileEncoding = "UTF-8", na.strings = "") |>
  filter(pos == "all") |> in_order()
rebuilt <- filter(all, pos == "all") |> in_order()
check <- all.equal(rebuilt[names(published)], published, tolerance = 1e-6, check.attributes = FALSE)
if (!isTRUE(check)) stop("Published top 50s not reproduced: ", paste(check, collapse = "; "))
cat("Published top 50s reproduced:", nrow(published), "rows\n")

rankings <- filter(all, pos == "ism") |> in_order()
support <- rankings |> group_by(target, year, tag, pos, word) |>
  summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5, .groups = "drop") |>
  arrange(target, year, tag, pos, desc(draws), median_rank, desc(mass), word)
stopifnot(all(grepl("ism$", rankings$word)), all(support$draws <= 5), all(rankings$rank <= 50))
write.csv(rankings, file.path(out, "rankings.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
write.csv(support, file.path(out, "support.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat("-ism rows:", nrow(rankings), "rankings,", nrow(support), "support,", n_distinct(rankings$word), "words\n")
