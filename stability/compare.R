# Follow-up on the original locked test books and common bootstrap indices.
root <- "exports/stability-20261220/results"
out <- "data/stability_20261220"
years <- sort(c(seq(1840,2000,20),1990))
read_table <- function(suffix) do.call(rbind,lapply(years,function(y){
  d <- read.csv(file.path(root,paste0("compare-",y,"-",suffix,".csv")))
  stopifnot(all(d$year==y),setequal(d$cap,c(2000,3000)))
  d
}))
m <- read_table("metrics")
b <- read_table("boot")
stopifnot(nrow(m)==20,nrow(b)==20000,all(is.finite(b$ap)),
          !anyDuplicated(m[c("year","cap")]),!anyDuplicated(b[c("year","cap","replicate")]),
          setequal(b$replicate,0:999))
ref <- read.csv("data/confirm_20261220/metrics.csv")
ref <- subset(ref,method=="full" & year %in% years)
f <- subset(m,cap==3000)
ref <- ref[match(f$year,ref$year),]
stopifnot(max(abs(ref$ap-f$ap))<1e-8,all(f$pages==ref$pages),
          all(f$positives==ref$positives),max(abs(ref$f1-f$f1))<1e-8)
two <- subset(m,cap==2000)
stopifnot(identical(two$year,f$year),all(two$pages==f$pages),all(two$positives==f$positives))
w <- merge(subset(b,cap==3000),subset(b,cap==2000),by=c("year","replicate"))
w$gain <- w$ap.x-w$ap.y
stopifnot(max(abs(subset(w,replicate==0)$gain-(f$ap-two$ap)))<1e-8)
interval <- function(x) {
  stopifnot(length(x)==1000,all(is.finite(x)))
  c(gain=x[1],lo=unname(quantile(x[-1],.025)),hi=unname(quantile(x[-1],.975)))
}
boot <- matrix(w$gain,nrow=1000)
ci <- rbind(t(apply(boot,2,interval)),interval(rowMeans(boot)))
tab <- data.frame(decade=c(as.character(years),"Mean"),
                  ap_2000=c(two$ap,mean(two$ap)),ap_3000=c(f$ap,mean(f$ap)),ci,
                  f1_2000=c(two$f1,mean(two$f1)),f1_3000=c(f$f1,mean(f$f1)))
print(tab,digits=4)
write.csv(m,file.path(out,"comparison_fits.csv"),row.names=FALSE)
write.csv(tab,file.path(out,"comparison.csv"),row.names=FALSE)
