suppressPackageStartupMessages({
  library(LiblineaR)
  library(quanteda)
  library(glmnet)
})
stopifnot(as.character(packageVersion("LiblineaR"))=="2.50.2")
transform_svm <- function(x,ca,te,weight) {
  freq <- Matrix::colSums(x)
  idf <- log(nrow(x)/pmax(1,Matrix::colSums(x>0)))
  f <- function(m) {
    if(is.null(m)) return(NULL)
    if(weight=="binary") m@x[] <- 1
    if(weight=="ppmi") m <- as(dfm_ppmi_worker(m,freq/sum(freq),sum(freq)),"dgCMatrix")
    if(weight=="tfidf") m@x <- m@x*rep.int(idf,diff(m@p))
    norm <- sqrt(Matrix::rowSums(m^2))
    as(Diagonal(x=1/pmax(norm,1e-12)) %*% m,"RsparseMatrix")
  }
  list(x=f(x),ca=f(ca),te=f(te))
}
svm_one <- function(z,type,cost,balanced,full=FALSE) {
  y <- factor(d$y,levels=c(FALSE,TRUE))
  wi <- if(balanced) setNames(as.numeric(length(y)/(2*table(y))),levels(y)) else NULL
  set.seed(seed)
  model <- LiblineaR(z$x,y,type=type,epsilon=.01,cost=cost,wi=wi,bias=1)
  sign <- if(as.character(model$ClassNames[1])=="TRUE") 1 else -1
  w <- as.numeric(model$W)*sign
  stopifnot(length(w)==ncol(z$x)+1L,identical(colnames(z$x),colnames(z$ca)))
  score <- function(m) as.numeric(m %*% head(w,-1))+tail(w,1)
  ca <- score(z$ca)
  if(!full) return(ap(d$cy,ca))
  # Compare the orientation of our sparse continuous score with solver classifications.
  stopifnot(identical(colnames(z$x),colnames(z$te)))
  pred <- predict(model,newx=z$ca)$predictions
  stopifnot(all((ca>0)==(as.character(pred)=="TRUE") | abs(ca)<1e-8))
  list(cal=ca,test=score(z$te),beta=setNames(head(w,-1),colnames(z$x)))
}
if(mode=="screenS") {
  cost <- c(.001,.01,.1,1,10)[id%%5+1]
  grid <- expand.grid(type=c(1L,5L),balanced=c(FALSE,TRUE))
  output <- do.call(rbind,paired(c("raw","binary","tfidf","ppmi"),function(weight){
    z <- transform_svm(d$x,d$ca,NULL,weight)
    data.frame(year,cost,weight,grid,ap=vapply(seq_len(nrow(grid)),function(j)
      svm_one(z,grid$type[j],cost,grid$balanced[j]),numeric(1)))
  }))
  print(output)
} else source("v3/full.R")
