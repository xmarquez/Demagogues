# Descriptive check of timing in the full twenty-decade series.
# After seeing the six within-book results, repeat on all archived test sets.
source("shared_turns/common.R")
source("shared_turns/pages.R")
set.seed(22122029)
ref <- subset(read.csv(file.path(prior,"transfer.csv")),target=="democracy" & scope=="all")
out <- list()
for(y in seq(1820,2010,10)) {
  message(y)
  for(f in frames) {
    p <- original(y,f)
    zs <- lapply(1:5,function(i)get_models(y,f,i,"shared"))
    l <- read_scores(zs,"liberty")
    b <- read_scores(zs,"freedom")
    for(s in c("all","neither")) {
      use <- if(s=="all") rep(TRUE,nrow(p)) else p$mask %in% 0:1
      v <- page_result(p,l,b,use)
      if(s=="all"){
        a <- subset(ref,year==y & frame==f)
        stopifnot(nrow(a)==2,all(a$pages==v$summary$pages),all(a$hits==v$summary$positive),
          abs(v$summary$lib-a$roc[a$source=="liberty"])<1e-4,
          abs(v$summary$free-a$roc[a$source=="freedom"])<1e-4)
      }
      ci <- quantile(resample_books(v$book),c(.025,.975),names=FALSE)
      out[[length(out)+1]] <- data.frame(year=y,frame=f,scope=s,v$summary,within_lo=ci[1],within_hi=ci[2])
    }
  }
}
result <- do.call(rbind,out)
stopifnot(nrow(result)==120,all(result$eligible>1))
# Repeat the point-estimate check, but keep the original six intervals for
# identical cells so that Monte Carlo variation cannot change quoted limits.
base <- read.csv(file.path(output,"baseline_transfer.csv"))
for(i in which(result$year %in% turn_years & result$frame=="intersection")) {
  j <- which(base$year==result$year[i] & base$scope==result$scope[i])
  stopifnot(length(j)==1,abs(base$within_gap[j]-result$within_gap[i])<1e-9,
            abs(base$gap[j]-result$gap[i])<1e-9)
  result[i,c("within_lo","within_hi")] <- base[j,c("within_lo","within_hi")]
}
save_table(result,"context")
print(subset(result,frame=="intersection" & scope=="all",
             select=c(year,eligible,gap,within_gap,within_lo,within_hi)),digits=3)
print(xtabs(within_gap~year+frame,subset(result,scope=="all")),digits=3)
