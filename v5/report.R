# Only fully paired windows make it to the site. Use the original democracy tables.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("v4/rank.R")
base <- "exports/v5-20261221"
out <- "data/v5_20261221"
dir.create(out,recursive=TRUE,showWarnings=FALSE)
old <- function(name) read.csv(file.path("data/v4_20261221",paste0(name,".csv")),
                               fileEncoding="UTF-8",na.strings="")
emit <- function(x,name)write.csv(x,file.path(out,paste0(name,".csv")),na="",row.names=FALSE,fileEncoding="UTF-8")
items <- list.files(file.path(base,"design"),pattern="^(liberty|freedom)-[0-9]{4}$")
stopifnot(length(items)>0)
read_design <- function(k,file)read.delim(file.path(base,"design",k,paste0(file,".tsv")),colClasses="character")
process <- function(k) {
  plan <- read.delim(file.path(base,"design",k,"plan.tsv"))
  a <- read_design(k,"draw")
  m <- read_design(k,"members")
  stopifnot(nrow(plan)==1,paste(plan$term,plan$year,sep="-")==k,
            !anyDuplicated(a$htid),!anyDuplicated(m[c("bib","rep")]),
            all(m$bib==a$bib[match(m$htid,a$htid)]),all(a$period==plan$year),
            setequal(m$htid,a$htid[a$role=="train"]),all(table(m$rep)==plan$cap),
            sum(a$role=="test")==plan$test,sum(a$role=="calibrate")==plan$calibrate,
            sum(a$role=="train")==plan$train,length(unique(m$rep))==5)
  load_draw <- function(i) {
    read <- function(tag)readRDS(file.path(base,"results",k,sprintf("%s-%d.rds",tag,i)))
    x <- read("linear")
    z <- read("tree")
    s <- bind_rows(x$metrics,z$metrics)
    w <- c(x$weights,z$weights)
    stopifnot(nrow(s)==4,all(s$target==plan$term),all(s$year==plan$year),all(s$draw==i),
              setequal(s$tag,c("elastic","svm","tree","bayes")),
              identical(x$sample,z$sample),all(x$inputs==unlist(x$sample[2:5])),
              x$sample$contributing<=plan$cap,all(s$converged),all(is.finite(s$ap)),
              all(is.finite(s$roc)),all(is.finite(s$f1)),all(is.finite(s$loss)),
              all(s$positive>0 & s$positive<s$test_pages),all(s$test_books<=plan$test))
    rows <- bind_rows(lapply(names(w),function(t) {
      stopifnot(!any(startsWith(names(w[[t]]),paste0(plan$term,"_"))))
      b <- ranked(w[[t]],target=plan$term)
      if(is.null(b))return(NULL)
      data.frame(target=plan$term,year=plan$year,draw=i,tag=t,b)
    }))
    list(scores=s,rankings=rows,sample=data.frame(target=plan$term,year=plan$year,draw=i,x$sample))
  }
  draws <- lapply(1:5,load_draw)
  scores <- bind_rows(lapply(draws,"[[","scores"))
  samples <- bind_rows(lapply(draws,"[[","sample"))
  stopifnot(nrow(unique(scores[c("test_books","test_pages","positive")]))==1,
            nrow(unique(samples[c("cal_pages","cal_pos","eligible_pages","eligible_pos","emitted")]))==1)
  list(roles=unique(data.frame(target=plan$term,year=plan$year,bib=a$bib,role=a$role)),
       plan=plan,scores=scores,samples=samples,rankings=bind_rows(lapply(draws,"[[","rankings")))
}
runs <- lapply(items,process)
pull_all <- function(key) bind_rows(lapply(runs,"[[",key))
stopifnot(!anyDuplicated(pull_all("roles")[c("target","bib")]))
coverage <- pull_all("plan") |> rename(target=term,train_union=train)
samples <- pull_all("samples")
scores <- pull_all("scores")
rankings <- pull_all("rankings")
performance <- scores |> group_by(target,year,tag) |>
  summarise(ap_min=min(ap),ap_max=max(ap),across(c(ap,f1,roc,loss),mean),
            pages=first(test_pages),hits=first(positive),test_n=first(test_books),.groups="drop") |>
  left_join(coverage[c("target","year","cap","calibrate","test")],by=c("target","year"))
support <- rankings |> group_by(target,year,tag,pos,word) |>
  summarise(draws=n(),median_rank=median(rank),mass=sum(mass)/5,.groups="drop") |>
  arrange(target,year,tag,pos,desc(draws),median_rank,desc(mass),word)
stopifnot(all(support$draws<=5),all(support$target!=support$word),nrow(scores)==20*length(items))
emit(coverage,"coverage")
emit(samples,"samples")
for (key in c("scores","rankings","performance","support")) {
  tab <- bind_rows(data.frame(target="democracy",old(key)),get(key))
  emit(tab,key)
}
print(performance |> group_by(target,tag,large=cap==3000) |>
      summarise(n=n(),across(c(ap,f1,roc),mean),.groups="drop"))
print(performance |> filter(tag=="tree") |> group_by(target) |>
      summarise(books=sum(test_n),pages=sum(pages),hits=sum(hits),ceiling=sum(cap==3000)))
print(table(subset(scores,tag=="tree")$target,subset(scores,tag=="tree")$step==600))
