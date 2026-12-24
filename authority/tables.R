# Make the public tables from the private results. Usage: Rscript authority/tables.R, after the archive is unpacked in
# exports/authority-20261223 (design/ and results/). Takes about a minute.
#
# The main tables have the names and columns of data/corrected_20261222, so the website can read both. The elastic net is
# the one from the longer penalty search, or the longest one for thin decades (longer.R). pos "ism" ranks the words ending in -ism among themselves, as isms/tables.R does.
# The family tables are the same models refitted with every word that starts with "authorit" hidden.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
base <- Sys.getenv("AUTHORITY_RESULTS", "exports/authority-20261223")
out <- Sys.getenv("AUTHORITY_TABLES", "data/authority_20261223")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
words <- c("authority", "authoritarian", "authoritarianism")
emit <- function(x, name) {
  write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

# Everything needed from one word and decade. Runs in a separate process, so it loads what it uses.
process <- function(item, base) {
  suppressPackageStartupMessages(library(dplyr))
  source("v4/rank.R", local = TRUE)
  design <- function(name) read.delim(file.path(base, "design", item, paste0(name, ".tsv")), colClasses = "character")
  plan <- read.delim(file.path(base, "design", item, "plan.tsv"))
  a <- design("draw")
  m <- design("members")
  stopifnot(nrow(plan) == 1, paste(plan$term, plan$year, sep = "-") == item, all(a$period == plan$year),
            !anyDuplicated(a$htid), !anyDuplicated(m[c("bib", "rep")]), all(m$bib == a$bib[match(m$htid, a$htid)]),
            setequal(m$htid, a$htid[a$role == "train"]), all(table(m$rep) == plan$cap), length(unique(m$rep)) == 5,
            all(tapply(a$role, a$bib, \(r) length(unique(r))) == 1),
            sum(a$role == "test") == plan$test, sum(a$role == "calibrate") == plan$calibrate)
  id <- function(i) data.frame(target = plan$term, year = plan$year, draw = i)
  load_draw <- function(i, suffix) {
    read <- function(kind) readRDS(file.path(base, "results", item, sprintf("%s%s-%d.rds", kind, suffix, i)))
    # authority/longer.R searched further where there are fewer than 3,000 training books
    x <- read(if (plan$cap < 3000) "linear-long" else "linear")
    z <- read("tree")
    s <- bind_rows(x$metrics, z$metrics)
    w <- c(x$weights, z$weights)
    stopifnot(nrow(s) == 4, setequal(s$tag, c("elastic", "svm", "tree", "bayes")), setequal(names(w), s$tag),
              all(s$target == plan$term), all(s$year == plan$year), all(s$draw == i), identical(x$sample, z$sample),
              x$sample$contributing <= plan$cap, all(s$converged), all(is.finite(unlist(s[c("ap", "roc", "f1", "loss")]))),
              all(s$positive > 0 & s$positive < s$test_pages), all(s$test_books <= plan$test))
    ranks <- bind_rows(lapply(names(w), function(tag) {
      hidden <- if (suffix == "") paste0(plan$term, "_") else "authorit"
      stopifnot(!any(startsWith(names(w[[tag]]), hidden)))
      main <- ranked(w[[tag]], target = plan$term)
      if (is.null(main)) return(NULL)
      isms <- ranked(w[[tag]][grepl("ism_[^_]+$", names(w[[tag]]))], target = plan$term)
      if (!is.null(isms)) isms <- isms |> filter(pos == "all") |> mutate(pos = "ism")
      data.frame(id(i), tag = tag, bind_rows(main, isms), row.names = NULL)
    }))
    first <- x$first$metrics
    short <- x$path[x$path$pick == "original", ]
    long <- x$path[x$path$pick == "extended", ]
    list(scores = s, rankings = ranks, sample = data.frame(id(i), x$sample),
         penalty = data.frame(id(i), first_ap = first$ap, longer_ap = long$ap, first_step = short$step,
                              longer_step = long$step, steps = long$path, nonzero = long$nonzero))
  }
  collect <- function(suffix) {
    d <- lapply(1:5, load_draw, suffix = suffix)
    parts <- lapply(c("scores", "rankings", "sample", "penalty"), \(k) bind_rows(lapply(d, `[[`, k)))
    stopifnot(nrow(unique(parts[[1]][c("test_books", "test_pages", "positive")])) == 1)
    setNames(parts, c("scores", "rankings", "samples", "penalty"))
  }
  list(plan = plan, roles = data.frame(word = plan$term, bib = unique(a$bib)), main = collect(""), family = collect("-family"))
}

items <- list.files(file.path(base, "design"), "^authorit[a-z]*-[0-9]{4}$")
cluster <- parallel::makeCluster(4)
runs <- parallel::parLapply(cluster, items, process, base = base)
parallel::stopCluster(cluster)
stopifnot(length(runs) > 0, !anyDuplicated(bind_rows(lapply(runs, `[[`, "roles"))))

plan <- bind_rows(lapply(runs, `[[`, "plan"))
found <- read.delim(file.path(base, "design", "coverage.tsv"))
coverage <- found |> rename(target = word, usable = usable_records) |>
  left_join(plan |> select(target = term, year, available, cap, calibrate, test, train_union = train), by = c("target", "year")) |>
  arrange(match(target, words), year)
stopifnot(all(!is.na(coverage$cap[coverage$fitted == 1 & paste(coverage$target, coverage$year, sep = "-") %in% items])))
emit(coverage, "coverage")

for (kind in c("main", "family")) {
  part <- function(name) bind_rows(lapply(runs, \(r) r[[kind]][[name]])) |> arrange(match(target, words), year, draw)
  scores <- part("scores")
  rankings <- part("rankings") |> arrange(match(target, words), year, draw, tag, pos, rank)
  support <- rankings |> group_by(target, year, tag, pos, word) |>
    summarise(draws = n(), median_rank = median(rank), mass = sum(mass) / 5, .groups = "drop") |>
    arrange(match(target, words), year, tag, pos, desc(draws), median_rank, desc(mass), word)
  performance <- scores |> group_by(target, year, tag) |>
    summarise(ap_min = min(ap), ap_max = max(ap), across(c(ap, f1, roc, loss), mean), pages = first(test_pages),
              hits = first(positive), test_n = first(test_books), .groups = "drop") |>
    left_join(plan |> select(target = term, year, cap, calibrate, test), by = c("target", "year")) |>
    arrange(match(target, words), year, tag)
  stopifnot(nrow(scores) == 20 * length(items), nrow(performance) == 4 * length(items), all(support$draws <= 5),
            all(support$target != support$word), all(rankings$rank <= 50))
  prefix <- if (kind == "main") "" else "family_"
  tables <- list(scores = scores, performance = performance, rankings = rankings, support = support, penalty = part("penalty"))
  if (kind == "main") tables$samples <- part("samples")
  for (name in names(tables)) emit(tables[[name]], paste0(prefix, name))
  cat("\n", kind, ": ", length(items), " decades, ", nrow(rankings), " ranked words\n", sep = "")
  print(as.data.frame(performance |> group_by(target, tag) |> summarise(decades = n(), across(c(ap, roc, f1), mean), .groups = "drop")))
  p <- tables$penalty
  cat("The longer penalty search stopped at its last value in", sum(p$longer_step == p$steps), "of", nrow(p),
      "fits. The first search of 35 values did in", sum(p$first_step == 35), "\n")
}
