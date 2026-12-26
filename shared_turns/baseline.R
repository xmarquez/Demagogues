# Rscript --vanilla shared_turns/baseline.R
source("shared_turns/common.R")
source("shared_turns/pages.R")
set.seed(22122026)
yr <- setNames(turn_years,turn_years)
reference <- subset(read.csv(file.path(prior,"transfer_draws.csv")),
                    frame=="intersection" & target=="democracy" & scope=="all")
base <- lapply(yr,function(y) {
  message(y)
  p <- original(y,"intersection")
  zs <- lapply(1:5,function(i)get_models(y,"intersection",i,"shared"))
  ans <- study_pages(y,"baseline",p,zs)
  z <- ans$rows[1,]
  ref <- subset(reference,year==y)
  stopifnot(nrow(ref)==10,all(ref$pages==z$pages),all(ref$hits==z$positive),
            abs(mean(ref$roc[ref$source=="liberty"])-z$lib)<1e-4,
            abs(mean(ref$roc[ref$source=="freedom"])-z$free)<1e-4)
  ans
})
result <- do.call(rbind,lapply(base,"[[","rows"))
delta <- intervals(base,"baseline")
save_table(result,"baseline_transfer")
save_table(delta,"baseline_changes")
print(result[,c("year","scope","positive","gap","eligible","within_gap","within_lo","within_hi")],digits=3)
print(delta,digits=3)
