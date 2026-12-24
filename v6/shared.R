suppressPackageStartupMessages(library(Matrix))
years <- c(1830,1860,1900,1940,1970,2000)
frames <- c("union","intersection","democracy")
terms6 <- c("democracy","liberty","freedom")
pairs6 <- combn(terms6,2,simplify=FALSE)
root6 <- if(dir.exists("old/v2"))"old" else "."
source(file.path(root6,"R/pilot_validation.R"))
source(file.path(root6,"v3/methods.R"))
source(file.path(root6,"v2/model.R"))
source(file.path(root6,"R/dfm_functions.R"))
load_meta <- function(year){
  read_design <- function(file) read.delim(sprintf("design/%s/%s.tsv",year,file),
                                      colClasses="character",quote="",na.strings=NULL)
  a <- read_design("draw")
  m <- read_design("members")
  check_book_roles(a)
  ref <- match(m$htid,a$htid)
  stopifnot(all(m$bib==a$bib[ref]),all(m$role==a$role[ref]),all(a$period==year),
            !anyDuplicated(m[c("frame","draw","bib")]),setequal(m$htid,a$htid),
            all(a$mask[ref[m$frame=="intersection"]]=="7"),
            all(as.integer(a$mask[ref[m$frame=="democracy"]])%%2==1))
  r <- read.delim(sprintf("checks/%s.tsv",year),quote="",na.strings=NULL,
                  colClasses=c("character","character","integer","integer","integer"))
  r$role <- a$role[match(r$htid,a$htid)]
  stopifnot(!anyNA(r),all(r$mask%in%0:7),!anyDuplicated(r[c("htid","seq")]))
  list(r=r,m=m,a=a,year=year)
}
read_int <- function(p) {
  n <- file.size(p)/4
  v <- readBin(p,"integer",n=n,size=4,endian="little")
  stopifnot(length(v)==n)
  v
}
# Read one shard at a time and keep only the selected rows, in original order.
read_x <- function(d,rows){
  stopifnot(!is.unsorted(rows,strictly=TRUE),length(rows)>0)
  use <- logical(nrow(d$r))
  use[rows] <- TRUE
  lex <- readLines(sprintf("checks/%s.vocab",d$year),encoding="UTF-8")
  stopifnot(!anyDuplicated(lex),!is.unsorted(d$r$shard))
  blocks <- lapply(unique(d$r$shard),function(j){
    ix <- which(d$r$shard==j)
    if(!any(use[ix]))return(NULL)
    base <- sprintf("checks/%s-%02d",d$year,j)
    map <- read_int(paste0(base,".map"))
    v <- read_int(paste0(base,".bin"))
    stopifnot(length(v)==2*sum(d$r$size[ix]))
    k <- 2L*which(rep.int(use[ix],d$r$size[ix]))
    list(id=map[v[k-1L]],count=v[k])
  })
  ids <- unlist(lapply(blocks,"[[","id"),use.names=FALSE)
  counts <- unlist(lapply(blocks,"[[","count"),use.names=FALSE)
  sizes <- d$r$size[rows]
  stopifnot(!anyNA(ids),all(counts>0),sum(sizes)==length(ids))
  active <- sort(unique(ids))
  sparseMatrix(i=rep.int(seq_along(rows),sizes),j=match(ids,active),x=as.numeric(counts),
    dims=c(length(rows),length(active)),dimnames=list(NULL,lex[active]))
}
labels <- function(mask) {
  a <- sapply(c(1L,2L,4L),function(b)bitwAnd(mask,b)>0L)
  colnames(a) <- terms6
  a
}
write_result <- function(z,file){
  saveRDS(z,paste0(file,".part"),compress=FALSE)
  stopifnot(file.rename(paste0(file,".part"),file))
  file
}
paired <- function(id,fun) {
  res <- parallel::mclapply(2L*id+0:1,fun,mc.cores=2L)
  for(z in res) if(inherits(z,"try-error"))message(z)
  stopifnot(all(vapply(res,function(z)is.character(z)&&!inherits(z,"try-error")&&file.exists(z),logical(1))))
}
