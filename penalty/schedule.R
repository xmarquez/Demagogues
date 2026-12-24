# Write the resource tables read by the submission scripts. Run from the project root.
source("cluster_resources.R")
r <- penalty_resources()
write_tsv <- function(x, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  write.table(x, con, quote = FALSE, sep = "\t", row.names = FALSE)
}
decades <- r$stage %in% c("fit", "transfer")
write_tsv(setNames(r[!decades, c("stage", "tasks", "limit", "gib", "minutes")],
                   c("study", "tasks", "limit", "gib", "minutes")), "penalty/resources.tsv")
write_tsv(r[decades, c("stage", "partition", "cpus", "limit", "gib", "minutes")], "penalty/decades_resources.tsv")
