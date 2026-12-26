# Post hoc diagnostic for pooled versus within-book AUC.
source("shared_turns/common.R")
source("shared_turns/pages.R")
source("shared_turns/pairs.R")
ref <- read.csv(file.path(output,"baseline_transfer.csv"))
run <- function(y){
  p <- original(y,"intersection")
  zs <- lapply(1:5,function(i)get_models(y,"intersection",i,"shared"))
  lib <- read_scores(zs,"liberty")
  free <- read_scores(zs,"freedom")
  m <- metadata(p)
  books <- m$format=="BK" & m$gov=="0"
  neither <- p$mask %in% 0:1
  scopes <- list(all=rep(TRUE,nrow(p)),neither=neither,books=books,books_neither=books & neither)
  do.call(rbind,lapply(names(scopes),function(s){
    ix <- scopes[[s]]
    a <- pair_gap(p[ix,],lib[ix,],free[ix,])
    v <- subset(ref,year==y & scope==s)
    stopifnot(nrow(v)==1,abs(v$gap-a$pool)<1e-9,abs(v$within_gap-a$equal)<1e-9)
    data.frame(year=y,scope=s,a)
  }))
}
ans <- do.call(rbind,lapply(turn_years,run))
save_table(ans,"pairs")
print(subset(ans,scope=="all"),digits=4)
