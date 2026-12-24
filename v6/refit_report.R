# Compare the longer v6 search with the published one and write the corrected tables.
# Run from the project root after v6/refit_fetch.ps1. Reads exports/v6-refit-20261222.
# Writes aggregate tables to data/corrected_20261222/v6. Leaves data/v6_20261222 alone.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
base <- "exports/v6-refit-20261222"
old <- "data/v6_20261222"
out <- "data/corrected_20261222/v6"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
files <- list.files(file.path(base, "results"), "^refit-.*[.]rds$", full.names = TRUE)
stopifnot(length(files) == 90)
runs <- lapply(files, function(f) {
  z <- readRDS(f)
  z$steps <- bind_rows(lapply(names(z$models), function(k) data.frame(model = k, path = length(z$models[[k]]$cal))))
  z[c("year", "frame", "draw", "original", "extended", "steps")]
})
pull <- function(pick, name) {
  bind_rows(lapply(runs, function(z) data.frame(year = z$year, frame = z$frame, draw = z$draw, z[[pick]][[name]])))
}
read_old <- function(name) read.csv(file.path(old, paste0(name, ".csv")), fileEncoding = "UTF-8", na.strings = "")
emit <- function(x, name) {
  write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
blank <- function(d) {
  if ("other" %in% names(d)) d$other[is.na(d$other)] <- ""
  d
}

# 1. The first 35 penalties must give back every published v6 result.
same <- function(new, name, keys) {
  a <- blank(read_old(name))
  if ("mask" %in% names(new)) new <- subset(new, mask != "family")
  cols <- setdiff(intersect(names(a), names(new)), "path")
  order_by <- function(d) d[do.call(order, c(unname(lapply(d[keys], as.character)), method = "radix")), cols]
  check <- all.equal(order_by(a), order_by(new), tolerance = 1e-5, check.attributes = FALSE)
  if (!isTRUE(check)) stop(name, " was not reproduced: ", paste(check, collapse = "; "))
  cat("Reproduced", nrow(a), "rows of", name, "\n")
}
same(pull("original", "metrics"), "scores", c("year", "frame", "draw", "target", "other", "mask"))
same(pull("original", "ranks"), "rankings", c("year", "frame", "draw", "target", "other", "mask", "word"))
same(pull("original", "similarities"), "similarity_draws", c("year", "frame", "draw", "target", "other"))
same(pull("original", "transfer"), "transfer_draws", c("year", "frame", "draw", "source", "target", "scope"))

# 2. Corrected tables, with the names and columns of the published ones plus the family-hidden fits.
m <- pull("extended", "metrics")
r <- pull("extended", "ranks")
s <- pull("extended", "similarities")
t <- pull("extended", "transfer")
stopifnot(nrow(m) == 1080, nrow(s) == 270, nrow(t) == 1080, all(m$converged), all(is.finite(m$loss)),
          all(m$ap > 0 & m$ap <= 1), all(s$js_bits >= 0 & s$js_bits <= 1))
perf <- m |>
  group_by(year, frame, target, other, mask) |>
  summarise(pages = first(pages), hits = first(hits), prevalence = first(prevalence), test_books = first(test_books),
            both_books = first(both_books), min_ap = min(ap), max_ap = max(ap), min_roc = min(roc), max_roc = max(roc),
            across(c(ap, roc, book_auc, f1, loss), mean), .groups = "drop")
sim <- s |>
  group_by(year, frame, target, other) |>
  summarise(lo = min(cosine), hi = max(cosine), across(c(js_bits, cosine, overlap50), mean), .groups = "drop")
trans <- t |>
  group_by(year, frame, source, target, scope) |>
  summarise(pages = first(pages), hits = first(hits), prevalence = first(prevalence),
            across(c(ap, own_ap, roc, own_roc), mean), .groups = "drop")
support <- r |>
  group_by(year, frame, target, other, mask, word) |>
  summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5, .groups = "drop") |>
  arrange(year, frame, mask, target, other, desc(draws), median_rank, desc(mass), word)
for (name in c("scores", "rankings", "similarity_draws", "transfer_draws", "performance", "similarity", "transfer",
               "support")) {
  emit(switch(name, scores = m, rankings = r, similarity_draws = s, transfer_draws = t, performance = perf,
              similarity = sim, transfer = trans, support = support), name)
}

# 3. What changed.
o <- pull("original", "metrics")
keys <- c("year", "frame", "draw", "target", "other", "mask")
both <- merge(o[c(keys, "step", "cal_ap", "ap", "roc", "book_auc", "nonzero")],
              m[c(keys, "step", "path", "cal_ap", "ap", "roc", "book_auc", "nonzero")],
              by = keys, suffixes = c("_original", "_extended"))
stopifnot(nrow(both) == 1080, all(both$cal_ap_extended >= both$cal_ap_original))
emit(both, "penalty_steps")
cat("\nFits choosing the last penalty: original search",
    sum(both$step_original == 35 & both$mask != "family"), "of 810, longer search",
    sum(both$step_extended == both$path), "of 1080\n")
print(as.data.frame(both |> filter(step_extended == path) |> count(year, frame, target, mask)))
cat("\nMean test average precision\n")
print(as.data.frame(both |> group_by(mask, target, other) |>
  summarise(original = mean(ap_original), extended = mean(ap_extended), .groups = "drop")), digits = 3)
so <- pull("original", "similarities")
cat("\nSimilarity of word weights\n")
print(as.data.frame(bind_rows(list(original = so, extended = s), .id = "pick") |>
  group_by(frame, target, other, pick) |>
  summarise(js_bits = mean(js_bits), cosine = mean(cosine), overlap50 = mean(overlap50), .groups = "drop")), digits = 3)

# 4. Cluster usage, one row per state. Slurm samples memory, so short peaks can be missed.
a <- read.delim(file.path(base, "accounting.txt"), sep = "|", header = FALSE, colClasses = "character",
                col.names = c("id", "task", "state", "seconds", "cores", "cpu", "rss", "vm", "start", "end", "node"))
cpu_hours <- function(v) {
  p <- strsplit(v, "-", fixed = TRUE)[[1]]
  u <- rev(as.numeric(strsplit(tail(p, 1), ":", fixed = TRUE)[[1]]))
  (sum(u * 60^(seq_along(u) - 1)) + if (length(p) > 1) 86400 * as.numeric(p[1]) else 0) / 3600
}
jobs <- a[!grepl(".", a$id, fixed = TRUE), ]
peak <- a$rss[match(paste0(jobs$id, ".batch"), a$id)]
# sacct can change units between batch steps in the same array.
stopifnot(nrow(jobs) == 45, !anyDuplicated(jobs$id), all(grepl("^[0-9]+([.][0-9]+)?[KMGT]$", peak)))
units <- sub("^[0-9.]+", "", peak)
peak_gib <- as.numeric(sub("[KMGT]$", "", peak)) * unname(c(K = 1024^-2, M = 1024^-1, G = 1, T = 1024)[units])
usage <- jobs |>
  mutate(allocated = as.numeric(seconds) * as.numeric(cores) / 3600, used = vapply(cpu, cpu_hours, 1),
         gib = peak_gib) |>
  group_by(task, state) |>
  summarise(tasks = n(), allocated_cpu_hours = sum(allocated), used_cpu_hours = sum(used),
            efficiency = sum(used) / sum(allocated), peak_gib = max(gib), .groups = "drop")
emit(usage, "accounting")
print(as.data.frame(usage))
