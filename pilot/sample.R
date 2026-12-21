# Read the frozen July archive, never the live targets store.
args <- commandArgs(TRUE)
cfg <- yaml::read_yaml("pilot/config.yml")
set.seed(cfg$seed)
files <- list.files("snapshot/archive", "^workset_meta_workset_feature_democracy_.*1700_2010_10_corpus_hathi_all$", full.names = TRUE)
stopifnot(length(files) == 1L)
catalog <- readRDS(files)
stopifnot(all(c("period", "htid", "ht_bib_key") %in% names(catalog)))
books <- as.data.frame(catalog[c("period", "htid", "ht_bib_key")])
books <- books[books$period %in% cfg$periods & !duplicated(books$htid), ]
books$bib <- as.character(books$ht_bib_key)
bad <- is.na(books$bib) | !nzchar(books$bib)
message("Missing bibliographic keys excluded: ", sum(bad))
books <- books[!bad, c("period","htid","bib")]
books <- books[sample.int(nrow(books)), ]
# Reserve whole bibliographic groups across *all* decades before sampling training.
books$role <- "train"
for (role in c("test","calibrate")) {
  for (year in cfg$periods) {
    candidates <- books$bib[books$period == year & books$role == "train"]
    reserve <- head(unique(candidates), cfg[[role]])
    books$role[books$bib %in% reserve] <- role
  }
}
draw <- do.call(rbind, lapply(cfg$periods, function(year) {
  b <- books[books$period == year, ]
  print(table(b$role))
  do.call(rbind, lapply(c("test","calibrate","train"), function(r) {
    part <- b[b$role == r, ]
    if (r != "train") part <- part[!duplicated(part$bib), ]
    head(part, cfg[[r]])
  }))
}))
stopifnot(!anyDuplicated(draw$htid), !anyDuplicated(unique(draw[c("bib","role")])$bib))
draw$shard <- (seq_len(nrow(draw)) - 1L) %% cfg$shards
print(table(draw$period, draw$role))
write.table(draw, "results/draw.tsv", sep = "\t", row.names = FALSE, quote = FALSE)
