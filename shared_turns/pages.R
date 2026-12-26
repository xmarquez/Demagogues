# Compare two transfer models on identical test pages. Per-book AUC requires both labels.
known <- read.delim(file.path(private,"catalog.tsv"),quote="",colClasses="character")
stopifnot(!anyDuplicated(known$htid))
metadata <- function(p) {
  m <- known[match(p$htid,known$htid),]
  stopifnot(all(m$htid==p$htid))
  m
}
# Each column is one draw. Apply the same page filter and average paired AUC differences.
page_result <- function(p,lib,free,keep) {
  ix <- which(keep)
  stopifnot(nrow(lib)==nrow(p),nrow(free)==nrow(p),ncol(lib)==5,ncol(free)==5)
  truth <- bitwAnd(p$mask,1L)>0L
  scored <- function(ii) {
    y <- truth[ii]
    if(!any(y) || all(y))return(rep(NA_real_,10))
    c(vapply(1:5,function(k)auc(y,lib[ii,k]),numeric(1)),
      vapply(1:5,function(k)auc(y,free[ii,k]),numeric(1)))
  }
  pool <- scored(ix)
  books <- split(ix,p$htid[ix])
  by_book <- t(vapply(books,scored,numeric(10)))
  by_book <- by_book[complete.cases(by_book),,drop=FALSE]
  delta <- by_book[,6:10]-by_book[,1:5]
  bp <- rowMeans(delta)
  leave <- (sum(bp)-bp)/(length(bp)-1)
  overall <- pool[6:10]-pool[1:5]
  stopifnot(length(bp)>1,all(is.finite(overall)))
  list(summary=data.frame(pages=length(ix),positive=sum(truth[ix]),test_books=length(books),
     lib=mean(pool[1:5]),free=mean(pool[6:10]),gap=mean(overall),draws_positive=sum(overall>0),
     eligible=length(bp),within_lib=mean(by_book[,1:5]),within_free=mean(by_book[,6:10]),
     within_gap=mean(bp),within_draws_positive=sum(colMeans(delta)>0),books_positive=sum(bp>0),
     books_tied=sum(bp==0),min_leave_book=min(leave),max_leave_book=max(leave)),book=bp)
}
read_scores <- function(zs,target) {
  out <- do.call(cbind,lapply(zs,function(z)z[[target]]$score))
  stopifnot(ncol(out)==5,all(is.finite(out)))
  out
}
# Book bootstrap conditional on the fitted models, with paired scores. No draw independence.
resample_books <- function(x,B=4000L) {
  n <- length(x)
  colMeans(matrix(sample(x,n*B,replace=TRUE),nrow=n))
}
study_pages <- function(y,rule,p,zs) {
  lib <- read_scores(zs,"liberty")
  free <- read_scores(zs,"freedom")
  meta <- metadata(p)
  books <- meta$format=="BK" & meta$gov=="0"
  neither <- p$mask %in% 0:1
  scopes <- list(all=rep(TRUE,nrow(p)),neither=neither)
  if(rule=="baseline") scopes <- c(scopes,list(books=books,books_neither=books & neither))
  boot <- list()
  rows <- lapply(names(scopes),function(s){
    v <- page_result(p,lib,free,scopes[[s]])
    boot[[s]] <<- resample_books(v$book)
    limits <- unname(quantile(boot[[s]],c(.025,.975)))
    data.frame(year=y,rule=rule,scope=s,v$summary,within_lo=limits[1],within_hi=limits[2])
  })
  list(rows=do.call(rbind,rows),boot=boot)
}
intervals <- function(out,rule) {
  q <- lapply(focal,function(y) {
    a <- out[[as.character(y)]]
    b <- out[[as.character(y-10)]]
    do.call(rbind,lapply(names(a$boot),function(s) {
      limits <- unname(quantile(a$boot[[s]]-b$boot[[s]],c(.025,.975)))
      d <- a$rows[a$rows$scope==s,]
      e <- b$rows[b$rows$scope==s,]
      data.frame(year=y,rule=rule,scope=s,pooled_change=d$gap-e$gap,
        within_change=d$within_gap-e$within_gap,within_lo=limits[1],within_hi=limits[2])
    }))
  })
  do.call(rbind,q)
}
