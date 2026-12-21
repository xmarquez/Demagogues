# Compare cache and the two releases with the actual July workset.
files <- list.files("snapshot/archive", "^workset_meta_workset_feature_democracy_.*1700_2010_10_corpus_hathi_all$", full.names = TRUE)
stopifnot(length(files) == 1L)
work <- readRDS(files)
ids <- unique(work$htid)
paths <- readLines("snapshot/local.paths.gz", encoding = "UTF-8")
cached <- chartr("+=,", ":/.", sub("[.]json[.]bz2$", "", basename(paths)))
print(c(files = length(paths), distinct = length(unique(cached)), eligible = length(ids),
        both = sum(ids %in% cached), outside = sum(!unique(cached) %in% ids)))
writeLines(sort(setdiff(ids, cached)), "results/missing-cache.txt")
writeLines(sort(setdiff(cached, ids)), "results/outside-workset.txt")
coverage <- data.frame(period = work$period, records = 1L, cached = as.integer(work$htid %in% cached))
for (v in c("2020.03", "2025.04")) {
  # Chunked membership, bounded RAM. The listing is an ID inventory, not a token index.
  con <- file(paste0("snapshot/", v, ".ids.txt"), "r", encoding = "UTF-8")
  present <- logical(length(ids))
  repeat {
    block <- readLines(con, n = 1000000L)
    if (!length(block)) break
    present[match(block, ids, nomatch = 0L)] <- TRUE
  }
  close(con)
  coverage[[paste0("in_", v)]] <- as.integer(present[match(work$htid, ids)])
}
coverage <- aggregate(. ~ period, coverage, sum)
write.csv(coverage, "results/coverage.csv", row.names = FALSE)
print(colSums(coverage[-1]))
