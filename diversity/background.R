# Save counts for a random sample of pages without democracy, for the transfer test.
# Usage on Rapoi: Rscript diversity/background.R YEAR CORES (cores unused).
source("diversity/evidence.R")
year <- as.integer(commandArgs(TRUE)[1])
d <- load_decade(year)
set.seed(77L + year)
i <- sort(sample(which(d$r$role == "train" & !d$r$yes), 15000))
x <- by_word(d$x[i, ])
saveRDS(list(pages = d$r[i, ], counts = x[, colSums(x > 0) > 0]), sprintf("results/%s-background.rds", year))
