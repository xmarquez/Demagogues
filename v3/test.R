# Local checks for tied score handling, calibration AP, census and reporting.
source("v3/methods.R")
stopifnot(nrow(tree_grid())==30)
set.seed(411)
for(i in 1:30) {
  y <- sample(c(TRUE,FALSE),200,replace=TRUE)
  p <- sample(1:10,200,replace=TRUE)
  target <- yardstick::average_precision_vec(factor(y,levels=c(FALSE,TRUE)),p,event_level="second")
  stopifnot(abs(ap(y,p)-target)<1e-12)
}
out <- "data/v3_20261220"
cells <- read.csv(file.path(out,"cells.csv"))
f <- read.csv(file.path(out,"feasibility.csv"))
stopifnot(all(cells$A_pages+cells$B_pages+cells$C_pages+cells$D_pages==cells$pages),
          all(cells$A_records<=cells$A_volumes & cells$A_volumes<=cells$A_pages),
          all(cells$within_volume_AB<=pmin(cells$A_volumes,cells$B_volumes)),
          !anyDuplicated(cells[c("year","term","split")]),nrow(f)==180,
          all(f$splits_passed %in% 0:100),all(f$draws_ok %in% 0:5))
cols <- c("A_pages","B_pages","C_pages","D_pages","volumes","records")
total <- subset(cells,split=="all")
for(key in cols) {
  combined <- Reduce("+",lapply(c("train","test","calibrate"),function(g) cells[cells$split==g,key]))
  stopifnot(all(total[[key]]==combined))
}
for(path in list.files("v3",pattern="[.]R$",full.names=TRUE)) parse(path)
cat("Calibration AP, census arithmetic, split integrity and parsing checks passed.\n")
