args <- commandArgs(TRUE)
mode <- args[1]
batch <- args[2]
id <- as.integer(args[3])
items <- readLines(file.path("state",batch,"requested"))
.libPaths(c(normalizePath("lib-candidate"),.libPaths()))
suppressPackageStartupMessages(library(Matrix))
source("R/pilot_validation.R")
source("pilot/read.R")
source("v2/model.R")
source("R/dfm_functions.R")
source("v3/methods.R")
cfg <- yaml::read_yaml("config/runs/democracy_v2.yml")$v2
save_result <- function(obj,path){
  tmp <- paste0(path,".part")
  saveRDS(obj,tmp,compress=FALSE)
  stopifnot(file.rename(tmp,path))
  path
}
paired <- function(index,fn){
  result <- parallel::mclapply(index,fn,mc.cores=2L,mc.preschedule=FALSE)
  stopifnot(all(vapply(result,function(x)is.character(x)&&!inherits(x,"try-error")&&file.exists(x),logical(1))))
}
input <- function(k,i) sprintf("checks/%s/%d.rds",k,i)
prepare <- function(k) {
  read_design <- function(name) read.delim(file.path("design",k,paste0(name,".tsv")),colClasses="character")
  plan <- read_design("plan")
  year <- as.integer(plan$year)
  term <- plan$term
  a <- read_design("draw")
  m <- read_design("members")
  check_book_roles(a)
  stopifnot(k==paste(term,year,sep="-"),!anyDuplicated(m[c("rep","bib")]),
            all(table(m$rep)==as.integer(plan$cap)),setequal(m$htid,a$htid[a$role=="train"]),
            all(m$bib==a$bib[match(m$htid,a$htid)]),all(a$period==year))
  path <- file.path("results",k)
  stopifnot(file.exists(file.path(path,"ready")))
  audit <- do.call(rbind,lapply(seq_len(as.integer(plan$shards))-1L,function(s)
    read.delim(file.path(path,"results",sprintf("shard-%02d-%d.tsv",s,year)),header=FALSE,
      col.names=c("htid","eligible","positive","emitted"),colClasses=c("character",rep("integer",3)))))
  old <- setwd(path)
  d <- read_period(year,a)
  setwd(old)
  stopifnot(!anyDuplicated(audit$htid),setequal(audit$htid,a$htid),
            identical(tabulate(match(d$rows$htid,audit$htid),nrow(audit)),audit$emitted),
            !anyDuplicated(d$rows[c("htid","seq")]),!any(startsWith(colnames(d$x),paste0(term,"_"))))
  ca <- which(d$rows$role=="calibrate")
  te <- which(d$rows$role=="test")
  truth <- d$rows$tier==0
  gc()
  paired(1:5,function(i){
    keys <- m$htid[m$rep==i]
    tr <- which(d$rows$htid %in% keys)
    stopifnot(all(d$rows$role[tr]=="train"),!any(d$rows$bib[tr] %in% d$rows$bib[c(ca,te)]))
    x <- d$x[tr,,drop=FALSE]
    v <- pilot_vocab(x,30000,target=term)
    z <- list(year=year,draw=i,target=term,cap=length(keys),x=x[,v,drop=FALSE],y=truth[tr],
              ca=d$x[ca,v,drop=FALSE],cy=truth[ca],te=d$x[te,v,drop=FALSE],ty=truth[te],
              test_books=length(unique(d$rows$htid[te])),
              sample=data.frame(contributing=length(unique(d$rows$htid[tr])),
              train_pages=length(tr),train_pos=sum(truth[tr]),cal_pages=length(ca),
              cal_pos=sum(truth[ca]),features=length(v),eligible_pages=sum(audit$eligible),
              eligible_pos=sum(audit$positive),emitted=sum(audit$emitted)))
    stopifnot(length(v)>1,all(vapply(z[c("y","cy","ty")],function(y)any(y)&&any(!y),logical(1))))
    message(k," ",i," ",nrow(z$x)," ",length(v))
    save_result(z,input(k,i))
  })
}
if(mode=="prepare"){
  prepare(items[id+1])
} else {
  stopifnot(mode %in% c("linear","tree"))
  source(paste0("v4/",mode,".R"))
  indices <- 2*id+0:1
  paired(indices[indices<5*length(items)],function(j){
    k <- items[j%/%5+1]
    i <- j%%5+1
    dest <- sprintf("results/%s/%s-%d.rds",k,mode,i)
    if(file.exists(dest))return(dest)
    d <- readRDS(input(k,i))
    stopifnot(k==paste(d$target,d$year,sep="-"),d$draw==i)
    seed <- d$year*100L+d$draw+731L
    set.seed(seed)
    out <- fit_draw(d,seed)
    out$metrics <- data.frame(target=d$target,out$metrics)
    out$sample <- d$sample
    save_result(out,dest)
  })
}
print(grep("^Vm(Peak|HWM)",readLines("/proc/self/status"),value=TRUE))
