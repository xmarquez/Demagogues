args <- commandArgs(TRUE)
mode <- args[1]
id <- as.integer(args[2])
.libPaths(c(normalizePath("lib-candidate"),.libPaths()))
suppressPackageStartupMessages(library(Matrix))
source("frozen/R/pilot_validation.R")
source("frozen/pilot/read.R")
source("frozen/v2/model.R")
source("frozen/R/dfm_functions.R")
source("prior/v3/methods.R")
cfg <- yaml::read_yaml("frozen/config/runs/democracy_v2.yml")$v2
save_ok <- function(x,path){
  tmp <- paste0(path,".part")
  saveRDS(x,tmp,compress=FALSE)
  stopifnot(file.rename(tmp,path))
  path
}
pair <- function(indices,f){
  z <- parallel::mclapply(indices,f,mc.cores=2L,mc.preschedule=FALSE)
  for(x in z) {
    if(is.null(x)) stop("Missing result")
    if(inherits(x,"try-error")) stop(as.character(x))
  }
  invisible(z)
}
input <- function(i) sprintf("checks/draw-%03d.rds",i)
if(mode=="prepare"){
  year <- 1700L+10L*id
  read_design <- function(name) read.delim(sprintf("frozen/design/%s-%d.tsv",name,year),colClasses="character")
  a <- read_design("draw")
  m <- read_design("members")
  check_book_roles(a)
  old <- setwd(if(year %in% cfg$anchors)"frozen/anchor" else "frozen")
  d <- read_period(year,a)
  setwd(old)
  ca <- which(d$rows$role=="calibrate")
  te <- which(d$rows$role=="test")
  truth <- d$rows$tier==0
  gc()
  pair(1:5,function(i){
    ix <- which(m$rep==i)
    stopifnot(!anyDuplicated(m$bib[ix]))
    tr <- which(d$rows$htid %in% m$htid[ix])
    stopifnot(all(d$rows$role[tr]=="train"),!any(d$rows$bib[tr] %in% d$rows$bib[c(ca,te)]))
    x <- d$x[tr,,drop=FALSE]
    v <- pilot_vocab(x,60000)
    z <- list(year=year,draw=i,cap=length(ix),x=x[,v,drop=FALSE],y=truth[tr],
              ca=d$x[ca,v,drop=FALSE],cy=truth[ca],te=d$x[te,v,drop=FALSE],ty=truth[te],
              test_books=length(unique(d$rows$htid[te])))
    stopifnot(length(v)>1,!any(startsWith(v,"democracy_")),
              all(vapply(z[c("y","cy","ty")],function(y) any(y) && any(!y),logical(1))))
    message(year," ",i," ",nrow(z$x)," ",length(v))
    save_ok(z,input(id*5+i-1))
  })
} else if(mode=="conditional") {
  source("v4/conditional.R")
} else {
  stopifnot(mode %in% c("tree","linear"))
  source(paste0("v4/",mode,".R"))
  pair(2*id+0:1,function(j){
    dest <- sprintf("results/%s-%03d.rds",mode,j)
    if(file.exists(dest)) return(dest)
    d <- readRDS(input(j))
    stopifnot(d$year==1700+10*(j%/%5),d$draw==j%%5+1)
    seed <- d$year*100L+d$draw+731L
    set.seed(seed)
    out <- fit_draw(d,seed)
    save_ok(out,dest)
  })
}
print(grep("^Vm(Peak|HWM)",readLines("/proc/self/status"),value=TRUE))
