# Rscript --vanilla shared20/report.R [baseline|pilot|full]
# Runs locally on private archives. Never write to either earlier study directory.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("v6/refit.R")
source("shared20/compare.R")
mode <- commandArgs(TRUE)[1]
if(is.na(mode)) mode <- "full"
stopifnot(mode %in% c("baseline","pilot","full"))
pilot <- years
extension <- setdiff(seq(1820,2010,10),pilot)
include <- if(mode=="full") sort(c(pilot,extension)) else pilot
masks <- if(mode=="baseline") "shared" else c("shared","strict")
base <- "exports/shared20-20261222"
out <- if(mode=="full") "data/shared20_20261222" else file.path(base,mode)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
emit <- function(d,name) {
  stopifnot(!any(c("htid","bib","seq") %in% names(d)))
  write.csv(d,file.path(out,paste0(name,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
}
read_csv <- function(dir, name) read.csv(file.path(dir,paste0(name,".csv")),na.strings="",fileEncoding="UTF-8")
if(mode=="full") source("shared20/audit.R")
old_design <- read_csv("data/v6_20261222","design")
plans <- if(mode=="full") bind_rows(old_design,design) else old_design
stopifnot(nrow(plans)==3*length(include),!anyDuplicated(plans[c("year","frame")]))
emit(arrange(plans,year,frame),"design")

read_draw <- function(y,f,i) {
  path <- function(folder,tag) file.path(folder,"results",sprintf("%s-%s-%s-%d.rds",tag,y,f,i))
  folder <- if(y %in% pilot) "exports/v6-refit-20261222" else base
  a <- readRDS(path(folder,"refit"))
  stopifnot(a$year==y,a$frame==f,a$draw==i,length(a$models)==12)
  m <- a$extended$metrics
  for (j in seq_len(nrow(m))) {
    key <- trimws(paste(m$mask[j],m$target[j],m$other[j]))
    score <- a$models[[key]]$cal
    stopifnot(length(score)==m$path[j],which.max(score)==m$step[j],all(is.finite(score)))
  }
  z <- c(list(year=y,frame=f,draw=i),a$extended)
  z$shared <- profiles20(a$models[paste("shared",terms6)])
  names(z$shared) <- terms6
  z$patterns <- NULL
  if(i==1) {
    pages <- readRDS(file.path(folder,"results",sprintf("pages-%s-%s.rds",y,f)))
    stopifnot(!anyDuplicated(pages[c("htid","seq")]), all(pages$mask %in% 0:7))
    z$patterns <- data.frame(pattern=0:7,pages=tabulate(pages$mask+1L,8L))
    # Validate the test records against the original design for this sample.
    ledger <- if(y %in% pilot) "exports/v6-20261222" else base
    choices <- read.delim(file.path(ledger,"design",y,"members.tsv"),quote="",na.strings=NULL,colClasses="character")
    test <- choices$htid[choices$frame==f & choices$role=="test"]
    stopifnot(length(test)==200,all(pages$htid %in% test),length(unique(pages$htid))==m$test_books[1])
  }
  if("strict" %in% masks) {
    b <- readRDS(path(base,"strict"))
    stopifnot(b$year==y,b$frame==f,b$draw==i,identical(names(b$models),terms6),
              all(terms6 %in% b$hidden))
    z$strict <- profiles20(b$models)
    for(t in terms6) {
      model <- b$models[[t]]
      stopifnot(model$metrics$step==which.max(model$cal),length(model$cal)==model$metrics$path,
                !any(grepl(paste(families6,collapse="|"),sub("_[^_]+$","",names(model$beta)))))
      info <- data.frame(target=t,other="",mask="strict")
      z$metrics <- bind_rows(z$metrics,cbind(info,model$metrics))
      z$ranks <- bind_rows(z$ranks,cbind(info,leading(z$strict[[t]])))
    }
  }
  z
}

collect <- function(y,f) {
  z <- lapply(1:5,function(i) read_draw(y,f,i))
  pulls <- function(name) bind_rows(lapply(z,function(a) data.frame(year=y,frame=f,draw=a$draw,a[[name]])))
  s <- bind_rows(lapply(masks,function(mask) compare20(z,mask)))
  reference <- pulls("similarities") |> arrange(target,other,draw)
  shared <- s |> filter(mask=="shared",comparison=="matched") |> arrange(target,other,draw)
  for(k in c("js_bits","cosine","overlap50")) stopifnot(max(abs(shared[[k]]-reference[[k]])) < 1e-8)
  p <- z[[1]]$patterns
  lab <- labels(p$pattern)
  m <- pulls("metrics")
  tr <- pulls("transfer")
  for(i in seq_len(nrow(m))) {
    v <- m[i,]
    hit <- lab[,v$target]
    ok <- if(v$mask=="pair") xor(hit,lab[,v$other]) else rep(TRUE,8)
    stopifnot(v$hits==sum(p$pages[ok & hit]), v$pages==sum(p$pages[ok]))
  }
  for(i in seq_len(nrow(tr))) {
    q <- tr[i,]
    ok <- if(q$scope=="all") rep(TRUE,8) else !lab[,q$source]
    stopifnot(sum(p$pages[ok])==q$pages,sum(p$pages[ok & lab[,q$target]])==q$hits)
    if(q$scope=="all") {
      own <- m[m$mask=="shared" & m$draw==q$draw & m$target==q$target,]
      stopifnot(abs(q$own_ap-own$ap)<1e-8,abs(q$own_roc-own$roc)<1e-8)
    }
  }
  list(metrics=m,ranks=pulls("ranks"),transfer=tr,comparisons=s,patterns=data.frame(year=y,frame=f,p))
}
groups <- list()
for(y in include) {
  message("Checking ",y)
  for(f in frames) groups[[paste(y,f)]] <- collect(y,f)
}
pull20 <- function(key) bind_rows(lapply(groups,"[[",key))
m <- pull20("metrics")
r <- pull20("ranks")
tr <- pull20("transfer")
s <- pull20("comparisons")
n <- length(include)*3
stopifnot(nrow(m)==n*5*(9+3*length(masks)),nrow(tr)==n*60,nrow(s)==n*105*length(masks),
          all(m$converged),all(m$features<=30000),all(m$path<=75),all(m$step<=m$path),
          all(m$hits>0 & m$hits<m$pages),all(m$train_pos>0 & m$cal_pos>0),
          all(is.finite(m$loss)),all(is.finite(m$book_auc)),all(m$ap>0 & m$ap<=1),
          all(is.finite(tr$ap)),all(is.finite(tr$roc)),all(s$js_bits>=0 & s$js_bits<=1),
          all(s$cosine>=0 & s$cosine<=1),all(r$word!=r$target),
          !any(r$word[r$mask %in% c("pair","strict","shared")] %in% terms6),
          !anyDuplicated(m[c("year","frame","draw","mask","target","other")]),
          !anyDuplicated(r[c("year","frame","draw","target","other","mask","word")]),
          all(r$mass>0&r$mass<=1),all(r$rank>=1&r$rank<=50))
source("shared20/tables.R")
