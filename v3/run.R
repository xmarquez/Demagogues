args <- commandArgs(TRUE)
mode <- args[1]
id <- as.integer(args[2])
years <- c(1860L,1900L,1920L,1940L,1970L,1990L)
.libPaths(c(normalizePath("lib-candidate"),.libPaths()))
suppressPackageStartupMessages(library(Matrix))
source("frozen/R/pilot_validation.R")
source("frozen/pilot/read.R")
source("frozen/v2/model.R")
source("frozen/R/dfm_functions.R")
cfg <- yaml::read_yaml("frozen/config/runs/democracy_v2.yml")$v2
save_checked <- function(x,path) {
  saveRDS(x,paste0(path,".part"),compress=FALSE)
  stopifnot(file.rename(paste0(path,".part"),path))
  invisible(path)
}
paired <- function(indices, fun) {
  ans <- parallel::mclapply(indices,fun,mc.cores=2,mc.preschedule=FALSE)
  for (x in ans) {
    if (is.null(x)) stop("Worker returned no result")
    if (inherits(x,"try-error")) stop(as.character(x))
  }
  ans
}
if(mode=="prepare"){
  year <- years[id+1]
  root <- "frozen/design/"
  tab <- function(name) read.delim(sprintf("%s%s-%s.tsv",root,name,year),colClasses="character")
  a <- tab("draw")
  check_book_roles(a)
  m <- tab("members")
  new <- subset(read.delim("reserve.tsv",colClasses="character"),period==year)
  stopifnot(nrow(new)==200,!any(new$bib %in% a$bib),!anyDuplicated(new$bib))
  test <- read_period(year,new)
  old <- setwd(if(year %in% cfg$anchors)"frozen/anchor" else "frozen")
  d <- read_period(year,a)
  setwd(old)
  ca <- which(d$rows$role=="calibrate")
  truth <- d$rows$tier==0
  gc()
  invisible(paired(0:5,function(i){
    ids <- m$htid[m$rep==max(1,i) & as.integer(m$position)<=if(i==0) 500 else 3000]
    tr <- which(d$rows$htid %in% ids)
    stopifnot(length(ids)==if(i==0) 500 else 3000,all(d$rows$role[tr]=="train"),
              !anyDuplicated(a$bib[match(ids,a$htid)]))
    x <- d$x[tr,,drop=FALSE]
    v <- pilot_vocab(x,if(i==0)10000 else 60000)
    z <- list(year=year,draw=i,x=x[,v,drop=FALSE],y=truth[tr],ca=d$x[ca,v,drop=FALSE],
              cy=truth[ca],te=if(i>0)align_test(test$x,v),ty=if(i>0)test$rows$tier==0,
              test_books=if(i>0)length(unique(test$rows$htid)))
    stopifnot(length(v)==if(i==0)10000 else 60000,!any(startsWith(v,"democracy_")))
    message(year," ",i," ",nrow(z$x)," ",nrow(z$ca)," ",nrow(z$te))
    save_checked(z,sprintf("checks/input-%d-%d.rds",year,i))
  }))
} else {
  source("v3/methods.R")
  screen <- startsWith(mode,"screen")
  year <- years[id%/%5+1]
  draw <- if(screen) 0L else id%%5+1L
  d <- readRDS(sprintf("checks/input-%d-%d.rds",year,draw))
  stopifnot(year==d$year,draw==d$draw)
  seed <- year*100L+draw+731L
  set.seed(seed)
  if(mode %in% c("screenX","long","winner")) source("v3/tree.R") else source("v3/linear.R")
  save_checked(output,sprintf("checks/%s-%02d.rds",mode,id))
}
print(grep("^Vm(Peak|HWM)",readLines("/proc/self/status"),value=TRUE))
