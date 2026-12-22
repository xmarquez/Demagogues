# Compare the confirmation study under the original and the longer penalty search.
# Usage: Rscript penalty/decades_tables.R [probe], after penalty/decades_fetch.ps1.
# The original choices must first give back every published number. The corrected
# tables keep the names and columns of data/confirm_20261220.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages({library(dplyr); library(tidyr)})
options(width = 150, digits = 4, dplyr.summarise.inform = FALSE)
probe <- identical(commandArgs(TRUE), "probe")
base <- "exports/transfer-20261222/results"
out <- "data/corrected_20261222/confirm"
old <- function(name) read.csv(file.path("data/confirm_20261220", paste0(name, ".csv")), fileEncoding = "UTF-8")
read_all <- function(kind) lapply(list.files(base, paste0("^", kind, "-.*rds$"), full.names = TRUE), readRDS)
same <- function(new, old, what) {
  check <- all.equal(as.data.frame(new)[names(old)], as.data.frame(old), tolerance = 1e-6, check.attributes = FALSE)
  if (!isTRUE(check)) stop(what, ": ", paste(check, collapse = "; "))
  cat("Published", what, "reproduced:", nrow(old), "rows\n")
}
fits <- read_all("fit")
metrics <- bind_rows(lapply(fits, "[[", "metrics"))
published <- old("metrics")
metrics <- left_join(metrics, published[c("year", "method", "contributing", "test_books", "calibration_books")],
                     by = c("year", "method"))
shared <- names(published)
first <- metrics |> filter(pick == "original") |> arrange(year, method)
same(first[shared], arrange(filter(published, year %in% first$year), year, method)[shared], "fits")
steps <- metrics |> select(year, method, pick, step, path, ap) |> pivot_wider(names_from = pick,
  values_from = c(step, ap))
if (probe) {
  print(as.data.frame(steps))
  quit(save = "no")
}
stopifnot(nrow(metrics) == 124, all(metrics$code == 0), !anyDuplicated(metrics[c("year", "method", "pick")]))
boot <- bind_rows(lapply(fits, "[[", "boot"))
transfer <- bind_rows(read_all("transfer")) |> group_by(to, method, pick) |>
  mutate(retained = ap / ap[from == to]) |> ungroup()
stopifnot(nrow(transfer) == 676, !anyDuplicated(transfer[c("from", "to", "method", "pick")]))

# Same summaries as confirm/report.R
by_distance <- function(x) {
  x |> filter(from >= 1840, to >= 1840, from != to) |>
    group_by(method, gap = cut(abs(from - to), c(0, 20, 90, 200), labels = c("10-20", "30-90", "100-160"))) |>
    summarise(pairs = n(), mean_retained = mean(retained)) |> ungroup() |> mutate(gap = as.character(gap))
}
by_decade <- function(m) {
  m |> group_by(year) |>
    summarise(n = max(cap), pages = first(pages), positive = first(positives), prevalence = first(prevalence),
              baseline = ap[method == "baseline"], standard = ap[method == "standard"], full = ap[method == "full"],
              masked = ap[method == "masked"], gain = full - baseline, retention = masked / full,
              precision = precision[method == "full"], recall = recall[method == "full"], f1 = f1[method == "full"])
}
by_method <- function(m) {
  m |> filter(year >= 1840) |> group_by(method) |>
    summarise(across(c(ap, roc, f1, f1_half, precision, recall, raw_loss, loss, prevalence), mean))
}
interval <- function(scope, z) {
  z |> group_by(replicate) |>
    summarise(combined = mean(full - baseline), volume = mean(standard - baseline), negatives = mean(full - standard),
              mask_cost = mean(full - masked), last_thousand = mean(standard - intermediate)) |>
    pivot_longer(-replicate, names_to = "contrast") |> filter(is.finite(value)) |> group_by(contrast) |>
    summarise(scope = scope, estimate = value[replicate == 0], lo = quantile(value[replicate > 0], .025),
              hi = quantile(value[replicate > 0], .975))
}
intervals <- function(b) {
  wide <- pivot_wider(b, names_from = "method", values_from = "ap")
  bind_rows(interval("3000", filter(wide, year >= 1840)), interval("all", wide),
            bind_rows(lapply(sort(unique(wide$year)), function(y) interval(as.character(y), filter(wide,
              year == y)))))
}
tables <- function(k) {
  m <- filter(metrics, pick == k) |> select(-pick)
  t <- filter(transfer, pick == k) |> select(-pick)
  list(metrics = m, by_decade = by_decade(m), methods = by_method(m), transfer = t, distance = by_distance(t),
       intervals = intervals(select(filter(boot, pick == k), -pick)))
}
one <- tables("original")
sort_transfer <- function(x) arrange(x, method, to, from)
same(sort_transfer(one$transfer), sort_transfer(old("transfer")), "transfer scores")
same(one$distance, old("distance"), "distance summary")
same(one$by_decade, old("by_decade"), "decade summary")
same(one$methods, old("methods"), "method summary")
same(one$intervals, old("intervals"), "intervals")
two <- tables("extended")

dir.create(out, recursive = TRUE, showWarnings = FALSE)
for (name in names(two)) write.csv(two[[name]], file.path(out, paste0(name, ".csv")), row.names = FALSE,
  fileEncoding = "UTF-8")
top <- bind_rows(lapply(fits, function(f) bind_rows(lapply(names(f$readers), function(k) {
  b <- f$readers[[k]]$extended$beta
  b <- head(sort(b[b > 0], decreasing = TRUE), 100)
  data.frame(year = f$metrics$year[1], method = k, term = names(b), beta = unname(b))
}))))
write.csv(top, file.path(out, "terms.csv"), row.names = FALSE, fileEncoding = "UTF-8")

show <- function(title, x) {
  cat("\n---", title, "\n")
  print(as.data.frame(x), row.names = FALSE)
}
show("Where the searches stopped", steps |> group_by(method) |>
       summarise(fits = n(), stopped_at_limit = sum(step_original == 35), moved = sum(step_extended > 35),
                 at_new_end = sum(step_extended == path), better = sum(ap_extended > ap_original)))
show("Retained by distance", inner_join(one$distance, two$distance, by = c("method", "gap", "pairs"),
                                        suffix = c("_published", "_longer")))
ten <- transfer |> filter(from >= 1840, to >= 1840)
show("Mean average precision on other decades and on their own", ten |>
       group_by(method, pick, own = from == to) |> summarise(ap = mean(ap)))
show("Pairs that beat the decade's own model", ten |> filter(from != to) |> group_by(method, pick) |>
       summarise(beat = sum(retained > 1), pairs = n()))
show("Methods, published", one$methods[c("method", "ap", "f1", "precision", "recall")])
show("Methods, longer", two$methods[c("method", "ap", "f1", "precision", "recall")])
show("Intervals, ten decades, longer", filter(two$intervals, scope == "3000"))
show("Gains by decade, longer", inner_join(two$by_decade[c("year", "n", "baseline", "full", "masked", "gain")],
                                          filter(two$intervals, contrast == "combined") |>
                                            transmute(year = suppressWarnings(as.integer(scope)), lo, hi),
                                              by = "year"))
show("The 1860s model on the 1990s, family removed", transfer |>
       filter(method == "masked", to == 1990, from %in% c(1860, 1990)) |> select(from, to, pick, ap, retained))
