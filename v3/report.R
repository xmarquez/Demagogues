source("v3/select.R")
previous <- read.csv("data/v2_20261220/metrics.csv")
fits <- collect("linear")
long <- collect("long")
tree <- collect("winner")
hold <- read.delim(file.path(base,"reserve.tsv"),colClasses="character")
stopifnot(nrow(hold)==1200,all(table(hold$period)==200),
          !anyDuplicated(hold$bib),!anyDuplicated(hold$htid))
scores <- function(xs) do.call(rbind,lapply(xs,"[[","metrics"))
s <- rbind(scores(fits),scores(long),scores(tree))
stopifnot(nrow(s)==270,all(table(s$tag,s$year)==5),!anyDuplicated(s[c("tag","year","draw")]),
          all(is.finite(s$ap)),all(is.finite(s$f1)),all(is.finite(s$loss)),
          all(s$converged),nrow(unique(s[c("year","test_pages","positive","test_books")]))==6)
inputs <- do.call(rbind,lapply(fits,function(f){
  m <- f$metrics
  stopifnot(nrow(f$nb)==144,nrow(f$choices)==3,
            abs(max(f$nb$cal_ap)-m$cal_ap[m$tag=="bayes"])<1e-6,
            max(f$choices$cal_ap)==m$cal_ap[m$tag=="elastic"])
  data.frame(year=m$year[1],draw=m$draw[1],as.data.frame(as.list(f$inputs)))
}))
check <- merge(inputs,subset(previous,primary & !mask & engine=="elastic"),
               by.x=c("year","draw"),by.y=c("year","rep"))
stopifnot(nrow(check)==30,all(check$train==check$train_pages),
          all(check$train_pos.x==check$train_pos.y),all(check$cal==check$cal_pages),
          all(check$cal_pos.x==check$cal_pos.y))
prior <- merge(subset(s,tag=="original_elastic"),check,by=c("year","draw"))
stopifnot(nrow(prior)==30,max(abs(prior$step-prior$selected))<1e-7)
for (item in c("nb","choices")) {
  grid <- do.call(rbind,lapply(fits,function(x)
    data.frame(year=x$metrics$year[1],draw=x$metrics$draw[1],x[[item]])))
  write.csv(grid,file.path(out,paste0(item,".csv")),row.names=FALSE)
}
means <- aggregate(cbind(ap,roc,f1,loss,brier,precision,recall)~year+tag,s,mean)
avg <- aggregate(cbind(ap,roc,f1,loss,brier,precision,recall)~tag,means,mean)
print(round(xtabs(ap~tag+year,means),5))
print(avg[order(-avg$ap),],digits=5)
print(unique(s[c("year","test_pages","positive","test_books")]))
print(table(s$setting[s$tag=="bayes"]))
print(table(s$setting[s$tag=="elastic"]))
for (what in c("long","winner","elastic","bayes")){
  ref <- if(what %in% c("long","winner"))"original_tree" else paste0("original_",what)
  pair <- merge(subset(s,tag==what),subset(s,tag==ref),by=c("year","draw"))
  print(c(what,mean(pair$ap.x-pair$ap.y),sum(pair$ap.x>pair$ap.y),sum(pair$ap.x==pair$ap.y)))
}
write.csv(s,file.path(out,"metrics.csv"),row.names=FALSE)
write.csv(means,file.path(out,"by_decade.csv"),row.names=FALSE)
write.csv(avg,file.path(out,"performance.csv"),row.names=FALSE)
