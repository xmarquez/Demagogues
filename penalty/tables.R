# Rebuild the published tables with the elastic net from the longer penalty search.
# Usage: Rscript penalty/tables.R, after penalty/fetch.ps1.
#
# The tables keep the names and columns of data/v5_20261221 and data/v4_20261221, so
# reports and the website can read them by changing the folder. SVM, Bayes and XGBoost
# rows are copied unchanged. The same code is first run on the original penalties and
# must give back every published elastic-net number.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("v4/rank.R")
fits_dir <- "exports/penalty-20261222/results"
out <- "data/corrected_20261222"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read_tab <- function(folder, name) {
  read.csv(file.path("data", folder, paste0(name, ".csv")), fileEncoding = "UTF-8", na.strings = "")
}
emit <- function(x, name) {
  write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
same <- function(new, old, what) {
  new <- as.data.frame(new)[names(old)]
  ok <- isTRUE(all.equal(new, old, tolerance = 1e-6, check.attributes = FALSE))
  if (!ok) print(all.equal(new, old, tolerance = 1e-6, check.attributes = FALSE))
  stopifnot(ok)
  cat("Published", what, "reproduced:", nrow(old), "rows\n")
}

# Four readers, three words ------------------------------------------------------------
published <- read_tab("v5_20261221", "scores")
coverage <- read_tab("v5_20261221", "performance") |> distinct(target, year, cap, calibrate, test)
files <- list.files(fits_dir, "^(democracy|concepts)-.*[.]rds$", full.names = TRUE)
fits <- lapply(files, function(f) readRDS(f)[[1]])
stopifnot(length(fits) == 480, all(vapply(fits, function(f) f$info$alpha == .1 && !f$info$mask, logical(1))))
target_of <- function(f) if (f$info$study == "democracy") "democracy" else sub("^concepts-([a-z]+)-.*", "\\1",
  f$info$name)

elastic_scores <- function(pick) {
  new <- bind_rows(lapply(fits, function(f) {
    data.frame(target = target_of(f), year = f$info$year, draw = f$info$draw, f$picks[f$picks$pick == pick, ])
  })) |> mutate(step = lambda)
  rows <- filter(published, tag == "elastic")
  i <- match(paste(rows$target, rows$year, rows$draw), paste(new$target, new$year, new$draw))
  stopifnot(!anyNA(i), !anyDuplicated(i))
  swap <- intersect(names(rows), setdiff(names(new), c("target", "year", "draw")))
  rows[swap] <- new[i, swap]
  rows
}
elastic_ranks <- function(pick) {
  bind_rows(lapply(fits, function(f) {
    t <- target_of(f)
    data.frame(target = t, year = f$info$year, draw = f$info$draw, tag = "elastic", ranked(f$beta[[pick]],
      target = t))
  }))
}
order_ranks <- function(x) arrange(x, target, year, draw, tag, pos, rank)
summarise_support <- function(rankings) {
  rankings |> group_by(target, year, tag, pos, word) |>
    summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5, .groups = "drop") |>
    arrange(target, year, tag, pos, desc(draws), median_rank, desc(mass), word)
}
summarise_performance <- function(scores) {
  scores |> group_by(target, year, tag) |>
    summarise(ap_min = min(ap), ap_max = max(ap), across(c(ap, f1, roc, loss), mean), pages = first(test_pages),
              hits = first(positive), test_n = first(test_books), .groups = "drop") |>
    left_join(coverage, by = c("target", "year"))
}
by_word <- function(x) arrange(x, target, year, tag, pos, word)

old_ranks <- order_ranks(read_tab("v5_20261221", "rankings"))
old_support <- read_tab("v5_20261221", "support")
same(elastic_scores("original"), filter(published, tag == "elastic"), "scores")
before <- elastic_ranks("original")
same(order_ranks(before), filter(old_ranks, tag == "elastic"), "word rankings")
same(by_word(summarise_support(before)), by_word(filter(old_support, tag == "elastic")), "word recurrence")

scores <- bind_rows(elastic_scores("extended"), filter(published, tag != "elastic")) |>
  mutate(tag = factor(tag, unique(published$tag))) |> arrange(target, year, draw, tag) |>
    mutate(tag = as.character(tag))
rankings <- order_ranks(bind_rows(elastic_ranks("extended"), filter(old_ranks, tag != "elastic")))
support <- bind_rows(summarise_support(filter(rankings, tag == "elastic")), filter(old_support, tag != "elastic")) |>
  arrange(target, year, tag, pos, desc(draws), median_rank, desc(mass), word)
performance <- summarise_performance(scores)
stopifnot(nrow(scores) == 1920, nrow(performance) == 384, !anyDuplicated(scores[c("target", "year", "draw", "tag")]),
          all(support$draws <= 5), all(support$target != support$word))
emit(scores, "scores")
emit(rankings, "rankings")
emit(support, "support")
emit(performance, "performance")

# Same summaries as v5/summary.R
large <- performance |> filter(cap == 3000, tag == "elastic") |> count(year) |> filter(n == 3) |> pull(year)
common <- filter(performance, year %in% large) |> group_by(target, tag) |>
  summarise(decades = n(), mean_prevalence = mean(hits / pages), across(c(ap, roc, f1, loss), mean), .groups = "drop")
crosswords <- merge(performance[c("target", "year", "tag", "cap")], data.frame(word = unique(performance$target)),
  by = NULL) |>
  filter(target != word) |> left_join(filter(support, pos == "all"), by = c("target", "year", "tag", "word")) |>
  mutate(draws = coalesce(draws, 0L), mass = coalesce(mass, 0), common_cap = year %in% large) |> select(-pos) |>
  arrange(target, word, year, tag)
same(filter(crosswords, tag != "elastic"), filter(read_tab("v5_20261221", "crosswords"), tag != "elastic"),
  "cross-word counts")
emit(common, "common")
emit(crosswords, "crosswords")

# Conditional study --------------------------------------------------------------------
kinds <- c("absent", "separate", "pooled", "interaction", "change", "decrease")
word_lists <- function(prefix, pick) {
  bind_rows(lapply(list.files(fits_dir, paste0("^", prefix, "-"), full.names = TRUE), function(f) {
    item <- readRDS(f)
    w <- lapply(item$weights, function(m) m[[pick]]$beta)
    w$change <- item$weights$interaction[[pick]]$change
    bind_rows(lapply(names(w), function(k) bind_rows(lapply(if (k == "change") c(1, -1) else 1, function(sign) {
      a <- head(sort(w[[k]][w[[k]] * sign > 0] * sign, decreasing = TRUE), 30)
      if (!length(a)) return(NULL)
      data.frame(year = item$scores$year[1], term = item$scores$term[1], kind = if (sign < 0) "decrease" else k,
                 rank = seq_along(a), word = names(a), weight = sign * as.numeric(a))
    }))))
  }))
}
order_lists <- function(x) arrange(x, year, term, match(kind, kinds), rank)
conditional_scores <- function(prefix, old, pick) {
  new <- bind_rows(lapply(list.files(fits_dir, paste0("^", prefix, "-"), full.names = TRUE),
    function(f) readRDS(f)$scores))
  new <- new[new$pick == pick, ]
  i <- match(paste(old$year, old$term, old$method), paste(new$year, new$term, new$method))
  stopifnot(!anyNA(i), !anyDuplicated(i))
  swap <- c("ap", "delta", "lo", "hi", "bootstrap", "lambda", "cal_ap", "code")
  old[swap] <- new[i, swap]
  old
}
for (prefix in c("context", "masked")) {
  table_name <- if (prefix == "context") "conditional" else "masked"
  old <- read_tab("v4_20261221", table_name)
  same(conditional_scores(prefix, old, "original"), old, paste(table_name, "scores"))
  same(order_lists(word_lists(prefix, "original")), order_lists(read_tab("v4_20261221", paste0(prefix, "_words"))),
       paste(table_name, "word lists"))
  emit(conditional_scores(prefix, old, "extended"), table_name)
  emit(order_lists(word_lists(prefix, "extended")), paste0(prefix, "_words"))
}
