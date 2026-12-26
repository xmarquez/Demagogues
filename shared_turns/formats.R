# Additional diagnostic after seeing the format refits. Hold the original fits fixed.
source("shared_turns/common.R")
source("shared_turns/pages.R")
baseline <- read.csv(file.path(output,"baseline_transfer.csv"))
out <- lapply(turn_years,function(y){
  p <- original(y,"intersection")
  a <- metadata(p)
  z <- lapply(1:5,function(i)get_models(y,"intersection",i,"shared"))
  lib <- read_scores(z,"liberty")
  free <- read_scores(z,"freedom")
  cases <- list(all=rep(TRUE,nrow(a)),omit_serial=a$format!="SE",omit_us_gov=a$gov=="0",
    books=a$format=="BK" & a$gov=="0")
  ref <- subset(baseline,year==y)
  do.call(rbind,lapply(names(cases),function(s) {
    v <- page_result(p,lib,free,cases[[s]])$summary
    if (s %in% c("all","books")) stopifnot(abs(v$gap-ref$gap[ref$scope==s])<1e-10)
    data.frame(year=y,scope=s,serials=length(unique(a$htid[cases[[s]] & a$format=="SE"])),
      us_gov=length(unique(a$htid[cases[[s]] & a$gov=="1"])),v)
  }))
})
d <- do.call(rbind,out)
save_table(d,"formats")
print(d[,c("year","scope","test_books","serials","us_gov","positive","gap","within_gap")],digits=4)
