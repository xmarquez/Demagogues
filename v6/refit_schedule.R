# Write the resource table read by v6/refit_submit.sh. Run from the project root.
source("cluster_resources.R")
con <- file("v6/refit_resources.tsv", "wb")
write.table(shared_refit_resources(), con, quote = FALSE, sep = "\t", row.names = FALSE)
close(con)
