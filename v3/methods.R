ap <- function(y,score) {
  stopifnot(is.logical(y),any(y),any(!y),length(y)==length(score),all(is.finite(score)))
  i <- order(score,decreasing=TRUE)
  last <- which(!duplicated(score[i],fromLast=TRUE))
  tp <- cumsum(y[i])[last]
  sum(diff(c(0,tp))*tp/last)/sum(y)
}
evaluate <- function(tag,setting,ca,te,prob=FALSE,step=NA_real_) {
  # Reuse calibration on the unbounded score scale for both SVM and Bayes.
  engine <- if(prob) "elastic" else "multinomial"
  s <- v2_score(list(cal=ca,test=te),engine,d$cy,d$ty)
  stopifnot(abs(s$ap-ap(d$ty,te))<1e-8,is.finite(s$f1),is.finite(s$loss))
  data.frame(year,draw,tag,setting,step,cal_ap=ap(d$cy,ca),test_books=d$test_books,
             test_pages=length(te),positive=sum(d$ty),s)
}
tree_grid <- function() {
  set.seed(3531)
  n <- 28
  grid <- data.frame(depth=sample(rep(c(3,5,7,9),7)),eta=sample(rep(c(.025,.05,.1,.1),7)),
      rows=sample(rep(c(.5,.8,1,.8),7)),cols=sample(rep(c(.3,.6,1,.3),7)),
      reg=sample(rep(c(.5,2,10,2),7)),child=sample(rep(c(1,5,20,5),7)))
  grid <- rbind(c(6,.05,.5,.5,.5,1),c(4,.1,.8,.6,2,5),grid)
  stopifnot(nrow(grid)==30,!anyDuplicated(grid))
  grid
}
