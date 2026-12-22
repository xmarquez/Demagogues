source("cluster_resources.R")
con <- file("shared20/resources.tsv", "wb")
write.table(shared20_resources(), con, quote = FALSE, sep = "\t", row.names = FALSE)
close(con)
