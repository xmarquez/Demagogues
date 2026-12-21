suppressPackageStartupMessages({
  library(LiblineaR)
  library(glmnet)
  library(quanteda)
})
stopifnot(as.character(packageVersion("LiblineaR"))=="2.50.2")
fit_draw <- function(d,seed){
  year <- d$year
  draw <- d$draw
  environment(evaluate) <- environment()
  v <- seq_len(min(30000,ncol(d$x)))
  x <- d$x[,v,drop=FALSE]
  ca <- d$ca[,v,drop=FALSE]
  te <- d$te[,v,drop=FALSE]
  # Keep the feature and smoothing recipe constant across historical periods.
  logtf <- function(m){m@x <- 1+log(m@x);m}
  z <- logtf(x)
  cond <- function(y) {
    count <- Matrix::colSums(z[y,,drop=FALSE])+.1
    count/sum(count)
  }
  pos <- cond(d$y)
  neg <- cond(!d$y)
  nb <- log(pos)-log(neg)
  score <- function(m) as.numeric(logtf(m)%*%nb)+qlogis(mean(d$y))
  b <- evaluate("bayes","logtf .1",score(ca),score(te))
  cfg$alpha <- .1
  el <- v2_elastic(x,d$y,ca,te,d$cy,cfg)
  e <- evaluate("elastic","alpha .1",el$cal,el$test,TRUE,el$selected)
  unit <- function(m){
    w <- as(dfm_ppmi_worker(m,el$freq/sum(el$freq),sum(el$freq)),"dgCMatrix")
    as(Diagonal(x=1/pmax(sqrt(Matrix::rowSums(w^2)),1e-12)) %*% w,"RsparseMatrix")
  }
  a <- unit(x)
  ac <- unit(ca)
  at <- unit(te)
  stopifnot(identical(colnames(a),colnames(ac)),identical(colnames(a),colnames(at)))
  set.seed(seed)
  model <- LiblineaR(a,factor(d$y,levels=c(FALSE,TRUE)),type=1,cost=.1,bias=1,epsilon=.01)
  sign <- if(as.character(model$ClassNames[1])=="TRUE")1 else -1
  weights <- as.numeric(model$W)*sign
  svm <- setNames(head(weights,-1),colnames(a))
  margin <- function(m) as.numeric(m%*%svm)+tail(weights,1)
  s <- margin(ac)
  pred <- predict(model,newx=ac)$predictions
  stopifnot(all((s>0)==(as.character(pred)=="TRUE")|abs(s)<1e-8))
  l <- evaluate("svm","L2 .1",s,margin(at))
  message(year," ",draw," AP ",paste(round(c(e$ap,l$ap,b$ap),3),collapse=" "))
  list(metrics=rbind(e,l,b),weights=list(elastic=el$beta,svm=svm,bayes=pos-neg),
       nb_log=nb,inputs=c(nrow(x),sum(d$y),nrow(ca),sum(d$cy)))
}
