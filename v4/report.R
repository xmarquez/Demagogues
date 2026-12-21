# Standalone publication of the archived all-decade and conditional runs.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
base <- "exports/v4-20261221/results"
out <- "data/v4_20261221"
years <- seq(1700,2010,10)
coverage <- read.csv("data/v2_20261220/coverage.csv")
old <- subset(read.csv("data/v2_20261220/metrics.csv"),primary & !mask & engine=="elastic")
plan <- read.csv(file.path(out,"design.csv"))
emit <- function(x,name)write.csv(x,file.path(out,paste0(name,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
source("v4/rank.R")
read_main <- function(i){
  load <- function(tag)readRDS(file.path(base,sprintf("%s-%03d.rds",tag,i)))
  x <- load("linear")
  z <- load("tree")
  m <- rbind(x$metrics,z$metrics)
  y <- years[1+i%/%5]
  j <- 1+i%%5
  ref <- old[old$year==y & old$rep==j,]
  stopifnot(nrow(ref)==1,all(m$year==y),all(m$draw==j),
            setequal(m$tag,c("elastic","svm","bayes","tree")),all(m$test_pages==ref$test_pages),
            all(m$positive==ref$test_pos),all(x$inputs==unlist(ref[c("train_pages","train_pos","cal_pages","cal_pos")])),
            all(is.finite(m$ap)),all(is.finite(m$roc)),all(is.finite(m$f1)))
  weights <- c(x$weights,z$weights)
  words <- bind_rows(lapply(names(weights),function(t){
    a <- ranked(weights[[t]])
    if(is.null(a))return(NULL)
    data.frame(year=y,draw=j,tag=t,a)
  }))
  list(metrics=m,words=words)
}
publish_models <- function(){
  runs <- lapply(0:159,read_main)
  scores <- bind_rows(lapply(runs,"[[","metrics"))
  ranks <- bind_rows(lapply(runs,"[[","words"))
  stopifnot(nrow(scores)==640,all(table(scores$year,scores$tag)==5),
            !anyDuplicated(scores[c("year","tag","draw")]))
  perf <- scores |> group_by(year,tag) |>
    summarise(ap_min=min(ap),ap_max=max(ap),across(c(ap,f1,roc,loss),mean),
              pages=first(test_pages),hits=first(positive),test_n=first(test_books),.groups="drop") |>
    left_join(coverage[c("year","cap","calibrate","test")],by="year")
  support <- ranks |> group_by(year,tag,pos,word) |>
    summarise(draws=n(),median_rank=median(rank),mass=sum(mass)/5,.groups="drop") |>
    arrange(year,tag,pos,desc(draws),median_rank,desc(mass),word)
  stopifnot(all(support$draws<=5),!any(support$word=="democracy"),
            all(perf$ap>=perf$ap_min),all(perf$ap<=perf$ap_max),any(perf$ap_max>perf$ap_min))
  emit(scores,"scores")
  emit(perf,"performance")
  emit(ranks,"rankings")
  emit(support,"support")
  print(perf |> group_by(tag,large=cap==3000) |> summarise(across(c(ap,f1,roc),mean),.groups="drop"))
  print(table(scores$converged))
  print(table(subset(scores,tag=="tree")$step==600))
  print(table(rank_year=ranks$tag[ranks$pos=="all"]))
}
publish_context <- function(masked=FALSE){
  prefix <- if(masked)"masked" else "context"
  cases <- filter(plan,role==1,supported)
  stopifnot(nrow(cases)==59)
  data <- lapply(seq_len(nrow(cases)),function(i){
    y <- cases$year[i]
    t <- cases$term[i]
    item <- readRDS(file.path(base,sprintf("%s-%s-%s.rds",prefix,y,t)))
    m <- item$metrics
    held <- filter(plan,year==y,term==t,role==3)
    stopifnot(nrow(m)==4,all(m$year==y),all(m$term==t),all(m$test_pos==held$A),
              all(m$test_pages==held$A+held$B),all(m$positive_records==held$A_records),
              all(is.finite(m$ap)),all(m$code==0),sum(m$method=="pooled")==1,
              all(abs(m$ap-m$ap[m$method=="pooled"]-m$delta)<1e-9))
    r <- bind_rows(lapply(names(item$weights),function(k){
      w <- item$weights[[k]]
      if(masked)stopifnot(!any(startsWith(names(w),"democra")))
      stopifnot(!any(names(w)%in%c("democracy",t)),all(is.finite(w)))
      bind_rows(lapply(if(k=="change") c(1,-1) else 1,function(sign){
        a <- sort(w[w*sign>0]*sign,decreasing=TRUE)
        if(!length(a))return(NULL)
        a <- head(a,30)
        data.frame(year=y,term=t,kind=if(sign<0)"decrease" else k,
                   rank=seq_along(a),word=names(a),weight=sign*as.numeric(a))
      }))
    }))
    list(metrics=m,words=r)
  })
  scores <- bind_rows(lapply(data,"[[","metrics"))
  words <- bind_rows(lapply(data,"[[","words"))
  stopifnot(nrow(scores)==236,!anyDuplicated(scores[c("year","term","method")]))
  emit(scores,if(masked)"masked" else "conditional")
  emit(words,paste0(prefix,"_words"))
  print(scores |> group_by(method) |> summarise(mean_ap=mean(ap),mean_change=mean(delta),med=median(delta),wins=sum(delta>0),
      above=sum(lo>0),below=sum(hi<0),min_boot=min(bootstrap)))
  print(scores |> filter(term=="marx") |> select(year,method,ap,delta,lo,hi))
  print(scores |> group_by(term,method) |> summarise(gain=mean(delta),.groups="drop") |>
          filter(method=="interaction") |> arrange(desc(gain)))
}
for(task in commandArgs(TRUE)) switch(task,main=publish_models(),context=publish_context(),masked=publish_context(TRUE),stop("Unknown stage"))
