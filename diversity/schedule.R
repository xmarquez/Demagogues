# Write the resource table read by diversity/submit.sh. Run from the project root.
source("cluster_resources.R")
con <- file("diversity/resources.tsv", "wb")
write.table(diversity_resources(), con, quote = FALSE, sep = "\t", row.names = FALSE)
close(con)
