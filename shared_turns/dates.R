# Post hoc comparison by catalogue rights year. The models remain fixed within decade.
source("shared_turns/common.R")
source("shared_turns/pages.R")
set.seed(22122028)
bands <- list(c(1910,1913),c(1914,1918),c(1919,1919),c(1940,1945),c(1946,1949))
dates <- do.call(rbind,lapply(focal,function(y) {
  p <- original(y,"intersection")
  m <- metadata(p)
  zs <- lapply(1:5,function(i)get_models(y,"intersection",i,"shared"))
  l <- read_scores(zs,"liberty")
  f <- read_scores(zs,"freedom")
  when <- as.integer(m$year)
  book <- m$format=="BK" & m$gov=="0"
  ranges <- Filter(function(b)b[1]%/%10==y%/%10,bands)
  do.call(rbind,lapply(ranges,function(b) {
    in_band <- when>=b[1] & when<=b[2]
    masks <- list(all=in_band,books=in_band & book,neither=in_band & p$mask %in% 0:1)
    do.call(rbind,lapply(names(masks),function(s) {
      z <- page_result(p,l,f,masks[[s]])
      ci <- quantile(resample_books(z$book),c(.025,.975),names=FALSE)
      data.frame(year=y,first=b[1],last=b[2],scope=s,z$summary,within_lo=ci[1],within_hi=ci[2])
    }))
  }))
}))
stopifnot(all(aggregate(test_books~year,subset(dates,scope=="all"),sum)$test_books==200))
save_table(dates,"dates")
print(dates[,c("first","last","scope","eligible","gap","within_gap","within_lo","within_hi")],digits=3)
