# Compare the two versions in separate R processes. Never load both DLLs together.
args <- commandArgs(TRUE)
year <- as.integer(args[1])
if (args[2] == "candidate") .libPaths(c(normalizePath("lib-candidate"), .libPaths()))
library(Matrix)
library(LiblineaR)
source("R/pilot_validation.R")
source("pilot/read.R")
version <- as.character(packageVersion("LiblineaR"))
message("LiblineaR ", version)
stopifnot(version == if (args[2] == "candidate") "2.50.2" else "2.10.24")
draw <- read.delim("results/draw.tsv", colClasses = "character")
check_book_roles(draw)
d <- read_period(year, draw)
set.seed(yaml::read_yaml("pilot/config.yml")$seed)
books <- head(sample(draw$htid[draw$period == year & draw$role == "train"]), 1000)
tr <- d$rows$htid %in% books & d$rows$tier <= 1
te <- d$rows$role == "test"
x <- d$x[tr, , drop = FALSE]
v <- pilot_vocab(x, 30000)
x <- x[, v, drop = FALSE]
z <- d$x[te, v, drop = FALSE]
y <- factor(d$rows$tier[tr] == 0, levels = c(FALSE, TRUE))
target <- d$rows$tier[te] == 0
cost <- 1 / mean(sqrt(Matrix::rowSums(x^2)))
wi <- setNames(as.numeric(length(y) / (2 * table(y))), levels(y))
# Keep epsilon fixed. Its default changed between the two releases.
t <- system.time({
  fit <- LiblineaR(as(x, "RsparseMatrix"), y, type = 1, epsilon = .01, cost = cost, wi = wi)
  test <- as(z, "RsparseMatrix")
  stopifnot(identical(colnames(test), colnames(x)))
  pred <- predict(fit, newx = test)$predictions
  stopifnot(identical(pred, predict(fit, newx = test)$predictions))
})
positive <- as.character(pred) == "TRUE"
stopifnot(!anyNA(pred), length(pred) == length(target))
prefix <- paste0("results/svm-", year, "-", args[2])
saveRDS(list(pred = positive, truth = target, w = fit$W), paste0(prefix, ".rds"))
write.csv(data.frame(year, version, elapsed = unname(t["elapsed"]), n = length(pred),
                     f1 = 2 * sum(positive & target) / (sum(positive) + sum(target))),
          paste0(prefix, ".csv"), row.names = FALSE)
print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"), value = TRUE))
