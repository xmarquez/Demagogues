# Compare the published penalty choice with the choice on the longer path.
# Usage: Rscript penalty/report.R [probe]. With "probe", only check reproduction.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages({library(dplyr); library(tidyr)})
source("v4/rank.R")
source("R/coefficient_stability.R")
source("v2/analysis.R")
probe <- identical(commandArgs(TRUE), "probe")
base <- "exports/penalty-20261222/results"
out <- "data/penalty_20261222"
options(width = 160, digits = 4, dplyr.summarise.inform = FALSE)
read_tab <- function(folder, name) read.csv(file.path("data", folder, paste0(name, ".csv")), fileEncoding = "UTF-8")
emit <- function(x, name) {
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
show <- function(title, x) {
  cat("\n---", title, "\n")
  print(as.data.frame(x), row.names = FALSE)
}
paths <- list.files(base, "[.]rds$", full.names = TRUE)
conditional <- grepl("^(context|masked)-", basename(paths))
fits <- unlist(lapply(paths[!conditional], readRDS), recursive = FALSE)
cases <- lapply(paths[conditional], readRDS)
picks <- bind_rows(lapply(seq_along(fits), function(i) data.frame(id = i, fits[[i]]$info, fits[[i]]$picks,
  row.names = NULL))) |>
  mutate(target = if_else(study == "concepts", sub("^concepts-([a-z]+)-.*$", "\\1", name), "democracy"))
cond <- bind_rows(lapply(cases, "[[", "scores"))

# 1. Does the first part of every path give back the published fit?
v2 <- read_tab("v2_20261220", "metrics") |> filter(engine == "elastic", primary) |>
  transmute(study = "democracy", target = "democracy", year, draw = rep, alpha = .5, mask, old_lambda = selected,
    old_ap = ap)
v3 <- read_tab("v3_20261220", "choices") |> transmute(study = "tuning", target = "democracy", year, draw, alpha,
  mask = FALSE,
                                                   old_lambda = step, old_ap = NA_real_)
v45 <- read_tab("v5_20261221", "scores") |> filter(tag == "elastic") |>
  transmute(study = if_else(target == "democracy", "democracy", "concepts"), target, year, draw, alpha = .1,
    mask = FALSE,
            old_lambda = step, old_ap = ap)
keys <- c("study", "target", "year", "draw", "alpha", "mask")
check <- picks |> filter(pick == "original", study != "control") |> left_join(bind_rows(v2, v3, v45), by = keys)
stopifnot(!anyNA(check$old_lambda))
bad <- check |> filter(abs(lambda / old_lambda - 1) > 1e-6 | (!is.na(old_ap) & abs(ap - old_ap) > 1e-6))
cat("Single-model fits:", nrow(check), "checked,", nrow(bad), "differ from the published penalty or score\n")
if (nrow(bad)) print(bad[c(keys, "lambda", "old_lambda", "ap", "old_ap")])
old <- bind_rows(mutate(read_tab("v4_20261221", "conditional"), mask = FALSE), mutate(read_tab("v4_20261221",
  "masked"), mask = TRUE))
if (nrow(cond)) {
  both <- cond |> filter(pick == "original") |> inner_join(old, by = c("year", "term", "mask", "method"),
    suffix = c("", "_old"))
  off <- with(both,
    abs(ap - ap_old) > 1e-6 | abs(lo - lo_old) > 1e-6 | abs(hi - hi_old) > 1e-6 | abs(lambda / lambda_old - 1) > 1e-6)
  cat("Conditional fits:", nrow(both), "checked,", sum(off), "differ from the published score, interval or penalty\n")
}
if (probe) {
  print(picks |> select(name, alpha, mask, pick, step, path, ap, nonzero))
  if (nrow(cond)) print(cond |> select(year, term, mask, method, pick, step, path, ap, delta, lo, hi))
  quit(save = "no")
}
stopifnot(length(fits) == 160 * 3 + 30 * 3 + 320 + 170, length(cases) == 118)

# 2. Where did each search stop?
wide <- picks |> select(study, target, year, draw, alpha, mask, pick, step, path, ap, cal_ap, nonzero) |>
  pivot_wider(names_from = pick, values_from = c(step, ap, cal_ap, nonzero))
where <- wide |> group_by(study, target, alpha, mask) |>
  summarise(fits = n(), stopped_at_limit = sum(step_original == 35), moved = sum(step_extended > step_original),
            at_new_end = sum(step_extended == path), median_step = median(step_extended),
            ap_published = mean(ap_original), ap_extended = mean(ap_extended),
              better = sum(ap_extended > ap_original),
            words_published = mean(nonzero_original), words_extended = mean(nonzero_extended)) |> ungroup()
where_cond <- cond |> select(year, term, mask, method, pick, step, path, ap) |>
  pivot_wider(names_from = pick, values_from = c(step, ap)) |> group_by(mask, method) |>
  summarise(fits = n(), stopped_at_limit = sum(step_original == 28), moved = sum(step_extended > step_original),
            at_new_end = sum(step_extended == path), ap_published = mean(ap_original),
              ap_extended = mean(ap_extended)) |> ungroup()
show("Where the searches stopped", where)
show("Where the conditional searches stopped", where_cond)
emit(wide, "fits")
emit(where, "stopping")
emit(where_cond, "stopping_conditional")

# 3. Does XGBoost still lead?
large <- read_tab("v5_20261221", "performance") |> filter(target == "democracy", cap == 3000, tag == "elastic") |>
  pull(year)
new <- wide |> filter(study %in% c("democracy", "concepts"), alpha == .1, !mask) |>
  transmute(target, year, draw, tag = "elastic_extended", ap = ap_extended)
scores <- bind_rows(select(read_tab("v5_20261221", "scores"), target, year, draw, tag, ap), new) |>
  filter(year %in% large)
readers <- scores |> mutate(era = if_else(year < 1900, "1830s-1890s", "1900s-2010s")) |>
  bind_rows(mutate(scores, era = "all 19 decades")) |>
  group_by(target, era, tag, year) |> summarise(ap = mean(ap)) |> summarise(ap = mean(ap)) |> ungroup() |>
  pivot_wider(names_from = tag, values_from = ap)
leads <- function(tab, elastic) tab |> filter(tag %in% c("tree", "svm", "bayes", elastic)) |> group_by(target, year,
  tag) |>
  summarise(ap = mean(ap)) |> slice_max(ap, n = 1) |> ungroup() |> count(target, tag) |> mutate(using = elastic)
wins <- bind_rows(leads(scores, "elastic"), leads(scores, "elastic_extended"))
gap <- scores |> filter(tag %in% c("tree", "elastic", "elastic_extended")) |> pivot_wider(names_from = tag,
  values_from = ap) |>
  group_by(target, year) |> summarise(gap_published = mean(tree - elastic),
    gap_extended = mean(tree - elastic_extended),
                                    tree_ahead = sum(tree > elastic_extended)) |> ungroup()
show("Mean average precision", readers)
show("Decades led, out of 19", wins)
show("XGBoost minus elastic net by decade, democracy", filter(gap, target == "democracy"))
emit(readers, "readers")
emit(wins, "leads")
emit(gap, "gaps")
# The v3 reserve books were never used to choose settings for the penalty.
best <- wide |> filter(study == "tuning") |> group_by(year, draw) |> slice_max(cal_ap_extended, n = 1,
  with_ties = FALSE) |> ungroup()
reserve <- read_tab("v3_20261220", "metrics") |> filter(tag %in% c("winner", "elastic", "svm1")) |> select(year,
  draw, tag, ap) |>
  bind_rows(transmute(best, year, draw, tag = "elastic_extended", ap = ap_extended)) |>
  group_by(tag, year) |> summarise(ap = mean(ap)) |> pivot_wider(names_from = tag, values_from = ap)
show("Alpha preferred on calibration books, 30 draws", count(best, alpha))
show("Fresh v3 test books", reserve)
print(colMeans(reserve[-1]))
emit(reserve, "reserve")

# 4. Do the word lists change?
main <- which(vapply(fits, function(f) f$info$study %in% c("democracy", "concepts") && f$info$alpha == .1, TRUE))
lists <- bind_rows(lapply(main, function(i) {
  t <- picks$target[match(i, picks$id)]
  bind_rows(lapply(names(fits[[i]]$beta), function(k) {
    r <- ranked(fits[[i]]$beta[[k]], target = t)
    if (is.null(r)) NULL else data.frame(target = t, year = fits[[i]]$info$year, draw = fits[[i]]$info$draw,
      pick = k, filter(r, pos == "all"))
  }))
}))
shared <- lists |> filter(year >= 1830) |> group_by(target, year, draw) |>
  summarise(shared = length(intersect(word[pick == "original"], word[pick == "extended"]))) |>
  group_by(target) |> summarise(mean_shared_top50 = mean(shared), lowest = min(shared))
watch <- list(democracy = c("liberty", "freedom"), liberty = c("democracy", "statue"), freedom = c("democracy",
  "degrees"))
counts <- bind_rows(lapply(names(watch), function(t) {
  expand_grid(target = t, word = watch[[t]], year = large, pick = c("original", "extended")) |>
    left_join(count(filter(lists, target == t), target, word, year, pick), by = c("target", "word", "year", "pick"))
})) |> mutate(n = coalesce(n, 0L)) |> pivot_wider(names_from = pick, values_from = n)
support <- lists |> filter(pick == "extended") |> group_by(target, year, word) |>
  summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5) |> ungroup() |>
  arrange(target, year, desc(draws), median_rank, desc(mass), word)
show("Top-50 words shared by the two choices, out of 50", shared)
show("Appearances out of five", counts)
emit(counts, "watched_words")
emit(support, "support")

# 5. Do neighbouring decades still differ more than samples of one decade?
mass <- function(ids, k) lapply(ids, function(i) coefficient_mass(fits[[i]]$beta[[k]]))
find <- function(s, y, a) with(distinct(picks, id, study, year, draw, alpha, mask), id[study == s & year == y &
  alpha == a & !mask][order(draw[study == s & year == y & alpha == a & !mask])])
turnover <- bind_rows(lapply(seq(1850, 2000, 10), function(y) bind_rows(lapply(c("original", "extended"),
  function(k) {
  within <- mean(vapply(c(y, y + 10), function(z) {
    p <- mass(find("control", z, .5), k)
    mean(vapply(seq(1, 9, 2), function(i) v2_js(p[[i]], p[[i + 1]]), numeric(1)))
  }, numeric(1)))
  data.frame(earlier = y, pick = k, between = v2_pairs(mass(find("democracy", y, .5), k), mass(find("democracy",
    y + 10, .5), k)), within)
})))) |> mutate(excess = between - within)
published <- read_tab("v2_20261220", "adjacent") |> filter(!mask, !is.na(disjoint))
o <- filter(turnover, pick == "original")
stopifnot(max(abs(o$between - published$between[match(o$earlier, published$earlier)])) < 1e-6,
          max(abs(o$within - published$disjoint[match(o$earlier, published$earlier)])) < 1e-6)
show("Divergence between and within decades", turnover |> group_by(pick) |>
       summarise(between = mean(between), within = mean(within), positive = sum(excess > 0), smallest = min(excess),
                 excess = mean(excess), of = n()))
emit(turnover, "turnover")

# 6. Does training on one context still help?
contexts <- cond |> group_by(mask, method, pick) |>
  summarise(ap = mean(ap), gain = mean(delta), wins = sum(delta > 0), above_zero = sum(lo > 0),
    below_zero = sum(hi < 0), cases = n()) |> ungroup()
terms <- cond |> filter(method == "separate") |> group_by(mask, term, pick) |> summarise(gain = mean(delta)) |>
  pivot_wider(names_from = pick, values_from = gain) |> arrange(mask, desc(extended))
show("Conditional models against shared weights", contexts)
show("Gain from a separate model by term", terms)
emit(cond, "conditional")
emit(contexts, "conditional_summary")
cat("\nAll", length(fits), "single-model fits and", length(cases), "conditional cases read.\n")

# 7. Cluster use, counting every task including the failed probes.
used <- read.delim("exports/penalty-20261222/accounting.txt", sep = "|", header = FALSE,
                   col.names = c("job", "name", "state", "elapsed", "cpus", "cpu_time", "rss")) |>
  filter(grepl("^pen-", name)) |>
  mutate(seconds = vapply(strsplit(cpu_time, "[-:]"), function(p) sum(rev(as.numeric(p)) * c(1, 60, 3600,
    86400)[seq_along(p)]), numeric(1)))
cost <- used |> group_by(task = name) |>
  summarise(tasks = n(), failed = sum(state != "COMPLETED"), allocated_cpu_hours = sum(elapsed * cpus) / 3600,
            used_cpu_hours = sum(seconds) / 3600, efficiency = used_cpu_hours / allocated_cpu_hours)
show("Cluster use", cost)
cat("Overall:", round(sum(cost$used_cpu_hours), 1), "of", round(sum(cost$allocated_cpu_hours), 1), "CPU-hours,",
    round(100 * sum(cost$used_cpu_hours) / sum(cost$allocated_cpu_hours)), "percent\n")
emit(cost, "accounting")
