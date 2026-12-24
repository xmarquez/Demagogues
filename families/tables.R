# Make the public tables from the refits. Usage: Rscript families/tables.R, after families/fetch.sh. About a minute.
#
# The tables have the names and columns of the family_ tables in data/authority_20261223, so the website reads both the
# same way. Test books and pages must be the published ones, since only the words offered to the models changed.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
base <- Sys.getenv("FAMILY_RESULTS", "exports/families-20261223")
out <- Sys.getenv("FAMILY_TABLES", "data/families_20261223")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
targets <- c("democracy", "liberty", "freedom")
emit <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")

process <- function(item, base) {
  suppressPackageStartupMessages(library(dplyr))
  source("v4/rank.R", local = TRUE)
  source("families/words.R", local = TRUE)
  term <- sub("-.*", "", item)
  year <- as.integer(sub(".*-", "", item))
  draws <- lapply(1:5, function(i) {
    path <- function(kind) file.path(base, "results", item, sprintf("%s-%d.rds", kind, i))
    x <- readRDS(path("linear"))
    # The longest search is only recorded: the published results that these are compared with stop at 65 values too
    longest <- if (file.exists(path("linear-long"))) readRDS(path("linear-long"))$path
    longest <- if (is.null(longest)) NA else longest$ap[longest$pick == "extended"]
    z <- readRDS(path("tree"))
    s <- bind_rows(x$metrics, z$metrics)
    w <- c(x$weights, z$weights)
    stopifnot(nrow(s) == 4, setequal(s$tag, c("elastic", "svm", "tree", "bayes")), setequal(names(w), s$tag), all(s$target == term),
              all(s$year == year), all(s$draw == i), all(s$converged), all(is.finite(unlist(s[c("ap", "roc", "f1", "loss")]))),
              x$features == z$features)
    id <- data.frame(target = term, year = year, draw = i)
    ranks <- bind_rows(lapply(names(w), function(tag) {
      stopifnot(!any(in_family(names(w[[tag]]), term)))
      isms <- ranked(w[[tag]][grepl("ism_[^_]+$", names(w[[tag]]))], target = term)
      if (!is.null(isms)) isms <- isms |> filter(pos == "all") |> mutate(pos = "ism")
      data.frame(id, tag = tag, bind_rows(ranked(w[[tag]], target = term), isms), row.names = NULL)
    }))
    p <- split(x$path, x$path$pick)
    list(scores = s, rankings = ranks,
         penalty = data.frame(id, first_ap = p$original$ap, longer_ap = p$extended$ap, first_step = p$original$step,
                              longer_step = p$extended$step, steps = p$extended$path, nonzero = p$extended$nonzero, longest_ap = longest))
  })
  lapply(c(scores = "scores", rankings = "rankings", penalty = "penalty"), \(k) bind_rows(lapply(draws, `[[`, k)))
}
items <- list.files(file.path(base, "results"), "^(democracy|liberty|freedom)-[0-9]{4}$")
cluster <- parallel::makeCluster(4)
runs <- parallel::parLapply(cluster, items, process, base = base)
parallel::stopCluster(cluster)

part <- \(name) bind_rows(lapply(runs, `[[`, name)) |> arrange(match(target, targets), year, draw)
scores <- part("scores")
rankings <- part("rankings") |> arrange(match(target, targets), year, draw, tag, pos, rank)
published <- read.csv("data/corrected_20261222/performance.csv", na.strings = "", fileEncoding = "UTF-8")
performance <- scores |> group_by(target, year, tag) |>
  summarise(ap_min = min(ap), ap_max = max(ap), across(c(ap, f1, roc, loss), mean), pages = first(test_pages),
            hits = first(positive), test_n = first(test_books), .groups = "drop") |>
  left_join(select(published, target, year, tag, cap, calibrate, test), by = c("target", "year", "tag")) |>
  arrange(match(target, targets), year, tag)
same <- inner_join(performance, published, by = c("target", "year", "tag"), suffix = c("", "_old"))
support <- rankings |> group_by(target, year, tag, pos, word) |>
  summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5, .groups = "drop") |>
  arrange(match(target, targets), year, tag, pos, desc(draws), median_rank, desc(mass), word)
stopifnot(nrow(scores) == 20 * length(items), nrow(performance) == 4 * length(items), !anyNA(performance$cap),
          nrow(same) == nrow(performance), all(same$pages == same$pages_old), all(same$hits == same$hits_old),
          all(same$test_n == same$test_n_old), all(support$draws <= 5), all(rankings$rank <= 50))
tables <- list(family_scores = scores, family_performance = performance, family_rankings = rankings, family_support = support,
               family_penalty = part("penalty"))
for (name in names(tables)) emit(tables[[name]], name)
cat(length(items), "decades,", nrow(rankings), "ranked words. Test pages match the published ones.\n")
same |> group_by(target, tag) |> summarise(decades = n(), visible = mean(ap_old), hidden = mean(ap), .groups = "drop") |>
  as.data.frame() |> print()
p <- tables$family_penalty
cat("Elastic net at its last value:", sum(p$longer_step == p$steps), "of", nrow(p), "fits. XGBoost at 600 trees:",
    sum(scores$tag == "tree" & scores$step >= 600), "\n")
filter(p, longer_step == steps) |> count(target, year) |> as.data.frame() |> print()
