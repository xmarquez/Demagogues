# Ensure every displayed point has a matched five-draw comparison.
if(.Platform$OS.type=="windows")invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
library(dplyr)
root <- "data/v5_20261221"
read_tab <- function(name,path=root)read.csv(file.path(path,paste0(name,".csv")),fileEncoding="UTF-8",na.strings="")
s <- read_tab("scores")
p <- read_tab("performance")
a <- read_tab("coverage")
r <- read_tab("rankings")
u <- read_tab("support")
z <- read_tab("samples")
sets <- c("democracy","liberty","freedom")
stopifnot(setequal(s$target,sets),nrow(p)==4*(nrow(a)+32),nrow(s)==5*nrow(p),nrow(z)==5*nrow(a),
          !anyDuplicated(s[c("target","year","tag","draw")]),
          !anyDuplicated(p[c("target","year","tag")]),
          all(s$ap>=0 & s$ap<=1),all(s$roc>=0 & s$roc<=1),all(s$converged),
          all(s$positive>0 & s$test_pages>s$positive),all(s$test_books>0),
          all(s$draw%in%1:5),all(s$year%in%seq(1700,2010,10)),
          all(z$features<=30000),all(z$train_pos>0),all(z$cal_pos>0))
for(t in sets){
  x <- subset(p,target==t)
  stopifnot(all(table(x$tag,x$year)==1),nrow(unique(x[c("year","pages","hits","test_n","cap")]))==nrow(x)/4)
}
for(i in seq_len(nrow(p))){
  m <- p[i,]
  d <- s[s$target==m$target & s$year==m$year & s$tag==m$tag,]
  stopifnot(nrow(d)==5,all(d$test_pages==m$pages),all(d$test_books==m$test_n),all(d$positive==m$hits),
            abs(min(d$ap)-m$ap_min)<1e-10,abs(max(d$ap)-m$ap_max)<1e-10)
  for(k in c("ap","roc","loss","f1"))stopifnot(abs(mean(d[[k]])-m[[k]])<1e-10)
}
for(key in c("performance","scores","support","rankings")){
  d <- switch(key,performance=p,scores=s,support=u,rankings=r)
  old <- read_tab(key,"data/v4_20261221")
  stopifnot(isTRUE(all.equal(old,d[d$target=="democracy",names(old)],check.attributes=FALSE)))
}
keys <- c("target","year","tag","pos","word")
stopifnot(!anyDuplicated(r[c(keys,"draw")]),!anyDuplicated(u[keys]),all(r$target!=r$word),
          all(r$rank%in%1:50),all(r$mass>0 & r$mass<=1),all(u$draws%in%1:5))
expected <- r |> group_by(across(all_of(keys))) |>
  summarise(n=n(),med=median(rank),share=sum(mass)/5,.groups="drop")
test <- inner_join(u,expected,by=keys)
stopifnot(nrow(test)==nrow(u),nrow(test)==nrow(expected),all(test$draws==test$n),
          all(test$median_rank==test$med),max(abs(test$share-test$mass))<1e-10)
html <- readLines(file.path(root,"index.html"),encoding="UTF-8")
stopifnot(!any(grepl('(__STYLE__|__SCRIPT__|__DATA__|<script src=|"htid"|/nfs/scratch/|"bib")',html)))
print(table(s$target,s$tag))
cat("Archived democracy tables unchanged. All matched draws, scores, rankings and recurrence checked.\n")
