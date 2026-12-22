# Lightweight, synthetic test. Run from the project root or the scratch run root.
source("v6/fit.R")
set.seed(846)
y <- labels(0:7)
stopifnot(identical(unname(colSums(y)),rep(4,3)),all(rowSums(y)==c(0,1,1,2,1,2,2,3)))
n <- 2400
role <- rep(c("train","calibrate","test"),c(1400,400,600))
truth <- sample(c(TRUE,FALSE),n,replace=TRUE)
x <- cbind(democracy_nn=as.integer(truth),democracy_vb=2L,liberty_nn=rpois(n,1),freedom_nnp=rpois(n,1),
           party_nn=rpois(n,.5+truth),people_nns=rpois(n,.7+truth),state_nn=rpois(n,2-truth))
x <- as(x,"dgCMatrix")
x[1,] <- 0
freq <- setNames(as.numeric(crossprod(x,as.numeric(role=="train"))),colnames(x))
exact <- transform6(x,freq,"democracy")
z <- transform6(x,freq,terms6)
stopifnot(!any(startsWith(colnames(exact),"democracy_")),ncol(exact)==5,ncol(z)==3,nrow(z)==n,all(z[1,]==0))
a <- elastic6(z,truth,role,rep(1,n),rep(TRUE,n),rep(1:120,each=20))
p <- profile6(a$beta)
s <- compare6(p,p)
stopifnot(a$metrics$pages==600,a$metrics$roc>.6,s$js_bits==0,abs(s$cosine-1)<1e-9,
          auc(c(FALSE,TRUE),c(.1,.1))==.5)
cat("Synthetic shared-page, masking, fitting, AUC and distance checks passed.\n")
# A sparse pair fit can have no coefficients leaning in one direction.
stopifnot(nrow(leading(profile6(c(test_nn=-1,second_nn=0))))==0,
          nrow(leading(profile6(c(test_nn=1,second_nn=0))))==1)
