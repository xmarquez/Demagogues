# Rscript stability/fit.R compare DECADE or fit DECADE
args <- commandArgs(TRUE)
mode <- args[1]
year <- as.integer(args[2])
out <- normalizePath("results")
if (mode=="compare") setwd("original")
source("confirm/common.R")
suppressPackageStartupMessages(library(glmnet))
if (mode=="compare") {
  d <- load_draw(year)
  tr_books <- with(d$draw,htid[role=="train"])
  stopifnot(length(tr_books)==3000)
  plan <- data.frame(rep=0L,cap=c(2000L,3000L))
} else {
  stopifnot(mode %in% c("fit","disjoint"),year %in% c(1860,1940,1990))
  draw <- read.delim("results/draw.tsv",colClasses="character")
  draw <- draw[draw$period==year,]
  members <- read.delim("results/members.tsv",colClasses="character")
  members <- members[members$period==year,]
  held <- read.delim("original/results/draw.tsv",colClasses="character")
  held <- held[held$role!="train",]
  stopifnot(nrow(members)==15000,!anyDuplicated(members[c("rep","bib")]),
            !any(members$bib %in% held$bib),!any(members$htid %in% held$htid),
            identical(members$bib,draw$bib[match(members$htid,draw$htid)]),
            setequal(draw$htid[draw$role=="train"],members$htid))
  for (role in c("calibrate","test")) {
    stopifnot(identical(draw$htid[draw$role==role],held$htid[held$role==role & held$period==year]))
  }
  audit <- do.call(rbind,lapply(0:15,function(i) read.delim(
    sprintf("results/shard-%02d-%s.tsv",i,year),header=FALSE,
    col.names=c("htid","eligible","positive","emitted"))))
  stopifnot(setequal(audit$htid,draw$htid),!anyDuplicated(audit$htid))
  d <- read_period(year,draw)
  d$draw <- draw
  stopifnot(!anyDuplicated(d$rows[c("htid","seq")]),
            identical(tabulate(match(d$rows$htid,audit$htid),nrow(audit)),audit$emitted))
  plan <- expand.grid(rep=1:5,cap=c(500,1000,2000,3000))
  if (mode=="disjoint") {
    members <- read.delim("results/disjoint.tsv",colClasses="character")
    members <- members[members$period==year,]
    pair <- ceiling(as.integer(members$rep)/2)
    stopifnot(nrow(members)==30000, all(table(members$rep)==3000),
              !anyDuplicated(data.frame(pair,bib=members$bib)),
              identical(members$bib,draw$bib[match(members$htid,draw$htid)]),
              all(members$htid %in% draw$htid[draw$role=="train"]))
    plan <- expand.grid(rep=1:10,cap=c(2000,3000))
  }
}
r <- d$rows
te <- which(r$role=="test")
ca <- which(r$role=="calibrate")
truth <- r$tier==0
test_books <- with(d$draw,htid[role=="test"])
test_idx <- match(r$htid[te],test_books)
stopifnot(length(test_books)==200,sum(d$draw$role=="calibrate")==120,!anyNA(test_idx))
set.seed(13771+year)
w <- cbind(1L,rmultinom(999,length(test_books),rep(1,length(test_books))))
one <- function(i) {
  rep <- plan$rep[i]
  cap <- plan$cap[i]
  if (mode!="compare") {
    m <- members[members$rep==rep,]
    tr_books <- m$htid[order(as.integer(m$position))]
  }
  books <- head(tr_books,cap)
  tr <- which(r$htid %in% books)
  stopifnot(length(unique(books))==cap,all(r$role[tr]=="train"))
  y <- truth[tr]
  x <- d$x[tr,,drop=FALSE]
  v <- pilot_vocab(x,30000L)
  x <- x[,v,drop=FALSE]
  freq <- colSums(x)
  weight <- function(x) as(dfm_ppmi_worker(x,freq/sum(freq),sum(freq)),"dgCMatrix")
  model <- glmnet(weight(x),as.integer(y),family="binomial",alpha=.5,nlambda=35,lambda.min.ratio=.04)
  pred <- predict(model,weight(d$x[ca,v]),type="response")
  event <- factor(truth[ca],levels=c(FALSE,TRUE))
  best <- which.max(apply(pred,2,function(p) yardstick::average_precision_vec(event,p,event_level="second")))
  lambda <- model$lambda[best]
  p <- as.vector(predict(model,weight(d$x[te,v]),s=lambda,type="response"))
  beta <- setNames(as.numeric(model$beta[,best]),v)
  scores <- pilot_metrics(truth[te],p,truth[ca],pred[,best])
  stopifnot(all(is.finite(beta)),sum(beta>0)>=50)
  metrics <- data.frame(year,rep,cap,contributing=length(unique(r$htid[tr])),
                        train_pages=length(tr),lambda,scores)
  message(year," rep ",rep," cap ",cap," AP ",round(scores$ap,5))
  memory_log()
  if (mode=="compare") {
    boot <- book_ap(truth[te],p,test_idx,w)
    stopifnot(all(is.finite(boot)),abs(boot[1]-scores$ap)<1e-8)
    if (cap==3000) {
      saved <- read.csv(paste0("results/",year,"-boot.csv"))
      ref <- saved$ap[saved$method=="full"]
      stopifnot(length(ref)==1000,max(abs(ref-boot))<1e-8)
    }
    return(list(metrics=metrics,boot=data.frame(year,cap,replicate=0:999,ap=boot)))
  }
  list(metrics=metrics,beta=beta[beta!=0])
}
gc()
ans <- pair_jobs(seq_len(nrow(plan)),one)
prefix <- file.path(out,paste0(mode,"-",year))
if (mode=="compare") {
  write.csv(do.call(rbind,lapply(ans,"[[","boot")),paste0(prefix,"-boot.csv"),row.names=FALSE)
} else {
  saveRDS(lapply(ans,"[[","beta"),paste0(prefix,"-beta.rds"))
}
write.csv(do.call(rbind,lapply(ans,"[[","metrics")),paste0(prefix,"-metrics.csv"),row.names=FALSE)
memory_log()
