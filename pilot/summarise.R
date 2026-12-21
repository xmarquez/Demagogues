# Run locally from the project root after extracting the pilot results bundle.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("R/pilot_validation.R")
cfg <- yaml::read_yaml("pilot/config.yml")
root <- commandArgs(TRUE)[1]
stopifnot(dir.exists(root))
out <- file.path(root, "summary")
dir.create(out, showWarnings = FALSE)
files <- function(pattern) list.files(file.path(root, "results"), pattern, full.names = TRUE)
read_many <- function(pattern) bind_rows(lapply(files(pattern), read.csv, fileEncoding = "UTF-8"))
save_table <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE)

draw <- read.delim(file.path(root, "results/draw.tsv"), colClasses = "character")
check_book_roles(draw)
audits <- files("^(shard-[0-9]+|topup)[.]tsv$")
audit <- bind_rows(lapply(audits[file.size(audits) > 0], read.delim, header = FALSE,
                           col.names = c("htid", "status", "eligible", "positive", "emitted")))
ok <- filter(audit, status == "read")
stopifnot(!anyDuplicated(ok$htid), setequal(draw$htid, ok$htid))
save_table(inner_join(draw, ok, by = "htid") |>
             group_by(period, role) |>
             summarise(volumes = n(), bibs = n_distinct(bib), eligible = sum(eligible),
                       positive = sum(positive), emitted = sum(emitted), .groups = "drop"), "samples")
fit <- read_many("^fit-[0-9]+-[0-9]+-[a-z_]+[.]csv$")
expect <- expand.grid(year = cfg$periods, cap = cfg$caps, replicate_id = seq_len(cfg$repeats)) |>
  inner_join(draw |> filter(role == "train") |> count(period) |> mutate(year = as.integer(period)), by = "year") |>
  filter(cap <= n)
stopifnot(nrow(fit) == 3 * nrow(expect) + 4 * sum(expect$cap == 1000),
          !anyDuplicated(fit[c("year","cap","replicate_id","method")]),
          all(is.finite(fit$ap)), all(is.finite(fit$loss)),
          all(fit$test_vols == cfg$test), all(fit$cal_vols == cfg$calibrate))
save_table(fit |> arrange(year, cap, method, replicate_id), "fits")
perf <- function(z) z |> summarise(n = n(), across(c(roc, ap, pr, f1_half, f1, precision, recall, raw_loss,
                                                    loss, brier, accuracy, prevalence), mean), .groups = "drop")
save_table(fit |> filter(cap == 1000) |> group_by(method) |> perf() |> arrange(desc(ap)), "models")
common <- expect |> filter(cap == max(cfg$caps)) |> distinct(year)
save_table(fit |> semi_join(common, by = "year") |> filter(method %in% c("elastic","lasso","xgb")) |>
             group_by(method, cap) |> perf(), "sizes")
termsets <- lapply(files("^fit-.*-terms[.]csv$"), function(path) {
  id <- strsplit(basename(path), "-", fixed = TRUE)[[1]]
  idx <- as.integer(id[2])
  data.frame(year = cfg$periods[1 + idx %% length(cfg$periods)], cap = as.integer(id[3]),
             method = id[4], rep = 1 + idx %/% length(cfg$periods),
             word = read.csv(path, fileEncoding = "UTF-8")$word)
}) |> bind_rows()
stability <- termsets |> group_by(year, cap, method) |>
  summarise(reps = n_distinct(rep), min_terms = min(table(rep)),
            shared = median(combn(unique(rep), 2, function(i) {
              length(intersect(word[rep == i[1]], word[rep == i[2]]))
            })), .groups = "drop")
stopifnot(nrow(stability) * cfg$repeats == nrow(fit), all(stability$reps == cfg$repeats))
save_table(stability, "stability")
transfer <- read_many("^transfer-.*csv$")
diag <- inner_join(transfer |> filter(from == to), fit |> filter(cap == 1000, replicate_id == 1, method == "elastic"),
                   by = c("to" = "year"))
stopifnot(nrow(transfer) == length(cfg$periods)^2, nrow(diag) == length(cfg$periods),
          max(abs(diag$ap.x - diag$ap.y)) < 1e-8)
save_table(transfer, "transfer")
splits <- read_many("^splits-.*csv$")
clusters <- read_many("^clusters-.*csv$")
stopifnot(nrow(splits) == 8 * length(cfg$periods), nrow(clusters) == 5 * length(cfg$periods))
save_table(splits |> group_by(year, protocol) |> summarise(across(c(roc, ap, overlap), mean),
                                                         .groups = "drop"), "splits")
save_table(clusters, "clusters")
versions <- read_many("^svm-.*csv$")
agreement <- lapply(cfg$periods, function(year) {
  x <- readRDS(file.path(root, paste0("results/svm-",year,"-baseline.rds")))
  y <- readRDS(file.path(root, paste0("results/svm-",year,"-candidate.rds")))
  stopifnot(identical(x$truth, y$truth), identical(colnames(x$w), colnames(y$w)))
  data.frame(year, changed = sum(x$pred != y$pred), correlation = cor(as.numeric(x$w), as.numeric(y$w)))
}) |> bind_rows()
save_table(left_join(versions, agreement, by = "year"), "versions")
save_table(read_many("^coverage[.]csv$"), "coverage")

# A second array at the largest feasible cap. The 1790s repeat of the
# unmasked 1,000-volume fit is an exact reproducibility check.
if (length(files("^followup-"))) {
  follow <- read_many("^followup-[0-9]+-[0-9]+-[a-z_]+[.]csv$")
  largest <- expect |> group_by(year, replicate_id) |> summarise(cap = max(cap), .groups = "drop")
  base <- fit |> filter(method == "elastic") |>
    semi_join(largest, by = c("year","cap","replicate_id"))
  key <- c("year","cap","replicate_id","method")
  paired <- bind_rows(base, follow)
  stopifnot(nrow(follow) == 2 * nrow(largest), !anyDuplicated(paired[key]),
            all(is.finite(follow$ap)), all(is.finite(follow$loss)),
            setequal(follow$method, c("more_masked","more_negatives")),
            nrow(anti_join(follow, base, by = c("year","cap","replicate_id","pages","positives"))) == 0)
  repeated <- inner_join(follow, fit, by = key)
  stopifnot(all(abs(repeated$ap.x - repeated$ap.y) < 1e-8))
  save_table(follow |> arrange(year, method, replicate_id), "followup")
  save_table(paired |> group_by(year, cap, method) |> perf(), "largest")
}
