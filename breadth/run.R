# Measure every sample and decade. Run on Rapoi through breadth/job.sh, after pages.py extract main.
# Usage: run.R weights | run.R measure | run.R probe (the largest sample only). Writes private results to results/.
source("breadth/measure.R")
cores <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "2"))
jobs <- expand.grid(decade = seq(2010, 1820, -10), sample = c("shared", "democracy"), stringsAsFactors = FALSE)
mode <- commandArgs(TRUE)[1]
which_jobs <- if (mode == "probe") 1L else seq_len(nrow(jobs))
load_job <- function(i) read_sample(sprintf("pages/main-%s-%d", jobs$sample[i], jobs$decade[i]))
each <- function(f) {
  z <- parallel::mclapply(which_jobs, f, mc.cores = cores, mc.preschedule = FALSE)
  for (v in z) if (is.null(v) || inherits(v, "try-error")) stop("Failed: ", as.character(v))
  z
}
if (mode == "weights") {
  z <- each(function(i) {
    d <- load_job(i)
    list(counts = word_counts(d), rows = d$rows[, c("numbers", "capitals")])
  })
  rows <- do.call(rbind, lapply(z, `[[`, "rows"))
  counts <- lapply(z, `[[`, "counts")
  saveRDS(list(w = weights_from(counts), cut = sapply(rows, quantile, .9), counts = counts), "results/weights.rds")
  w <- readRDS("results/weights.rds")
  cat(length(w$w), "words. Limits for numbers and capitals:", w$cut, "\n")
} else {
  base <- readRDS("results/weights.rds")
  z <- each(function(i) {
    d <- load_job(i)
    w <- base$w
    nouns <- if (jobs$sample[i] == "shared") kinds[1:3] else "democracy"
    # Weights from this decade alone, for the same vocabulary.
    share <- with(base$counts[[i]], setNames(share, word))[names(w)]
    own <- setNames(log(1 / pmax(share, min(share[share > 0], na.rm = TRUE), na.rm = TRUE)), names(w))
    use <- intersect(colnames(d$x), names(w))
    drop <- near_copies(d$x[, use], d$rows$book, w[use])
    r <- d$rows
    b <- d$books
    us <- b$book[grepl("^..u$", b$place)]
    uk <- b$book[grepl("^..k$", b$place)]
    m <- function(..., draws = 10, weight = w) measure(d, weight, nouns, drop = drop, draws = draws, ...)
    out <- list(main = m(draws = 20),
                lower = m(keep = r$democracy == 0 | r$lower == 1),
                no_lists = m(keep = r$numbers <= base$cut[[1]] & r$capitals <= base$cut[[2]]),
                first_edition = m(books = b$book[tolower(b$first) == "true"]),
                us = m(books = us), uk = m(books = uk), own_weights = m(weight = own), longer = m(size = 80), copies_kept = measure(d, w, nouns, draws = 10),
                half_odd = m(books = b$book[b$book %% 2 == 1]), half_even = m(books = b$book[b$book %% 2 == 0]),
                first_250 = m(most = 250), first_500 = m(most = 500))
    message(jobs$sample[i], " ", jobs$decade[i], ": ", length(drop), " near copies")
    list(sample = jobs$sample[i], decade = jobs$decade[i], read = nrow(b), copies = length(drop), checks = out,
         attrition = colSums(b[, grep("^(before|after)_", names(b))] > 0))
  })
  saveRDS(z, sprintf("results/%s.rds", if (mode == "probe") "probe" else "breadth"))
}
