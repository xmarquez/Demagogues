# One task fits two independent draws in a private scratch directory.
source("v6/refit.R")
catalog <- read.delim("catalog.tsv", quote="", colClasses="character")
terms <- read.delim("terms.tsv", quote="", colClasses="character")
stopifnot(!anyDuplicated(catalog$htid), !anyDuplicated(terms$word),
          all(catalog$gov %in% c("0","1")), all(c("war","formula") %in% terms$group))
fit_turn <- function(id) {
  y <- seq(1900,1950,10)[id %/% 5+1]
  i <- id %% 5+1
  file <- sprintf("results/%s-%s.rds",y,i)
  stopifnot(!file.exists(file))
  d <- load_meta(y)
  m <- d$m[d$m$frame=="intersection" & d$m$draw %in% c(0,i),]
  stopifnot(!anyDuplicated(m$bib), sum(m$role=="train")==1500,
            sum(m$role=="calibrate")==120, sum(m$role=="test")==200)
  rows <- which(d$r$htid %in% m$htid)
  r <- d$r[rows,]
  x <- read_x(d,rows)
  rm(d)
  gc()
  meta <- catalog[match(r$htid,catalog$htid),]
  stopifnot(all(meta$htid==r$htid),all(as.integer(meta$year)%/%10==y%/%10))
  book <- meta$format=="BK" & meta$gov=="0"
  run <- function(rule) {
    use <- if(rule %in% c("books","combined")) book else rep(TRUE,nrow(r))
    a <- r[use,]
    xx <- if(all(use)) x else x[use,,drop=FALSE]
    truth <- labels(a$mask)
    train <- a$role=="train"
    w <- ifelse(train & a$mask==0,16,1)
    freq <- setNames(as.numeric(crossprod(xx,w*train)),colnames(xx))
    drop <- terms$word[terms$group==rule | rule=="combined"]
    hidden <- unique(c(terms6,drop))
    z <- transform6(xx,freq,hidden)
    stopifnot(!any(sub("_[^_]+$","",colnames(z)) %in% hidden))
    rm(xx)
    gc()
    fits <- lapply(terms6,function(t) {
      b <- path6(z,truth[,t],a$role,w,rep(TRUE,nrow(a)),a$htid)
      f <- b$extended
      stopifnot(f$metrics$step==which.max(b$cal),f$metrics$converged,any(f$beta>0))
      message(y," ",i," ",rule," ",t," step ",f$metrics$step)
      list(beta=f$beta[f$beta!=0],metrics=f$metrics,score=pack_score(f$score))
    })
    names(fits) <- terms6
    list(fits=fits,hidden=hidden,pages=a[a$role=="test",c("htid","seq","mask")])
  }
  rules <- c("books","war","formula","combined")
  ans <- lapply(setNames(rules,rules),run)
  saveRDS(list(year=y,draw=i,rules=ans),paste0(file,".part"))
  stopifnot(file.rename(paste0(file,".part"),file))
  file
}
paired(as.integer(commandArgs(TRUE)[1]),fit_turn)
