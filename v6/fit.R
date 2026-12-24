# Nine elastic nets per draw. The shared-mask scores also evaluate all six transfers.
source("v6/shared.R")
suppressPackageStartupMessages(library(glmnet))
cfg <- yaml::read_yaml(file.path(root6,"config/runs/democracy_v2.yml"))$v2
profile6 <- function(b){
  a <- rowsum(matrix(pmax(as.numeric(b),0)),sub("_[^_]+$","",names(b)),reorder=FALSE)
  w <- setNames(a[,1],rownames(a))
  stopifnot(all(is.finite(w)))
  if(sum(w)>0) w/sum(w) else w
}
leading <- function(w) {
  k <- head(order(-w,names(w),method="radix"),50)
  k <- k[w[k]>0]
  data.frame(word=names(w)[k],rank=seq_along(k),mass=unname(w[k]))
}
compare6 <- function(a,b){
  stopifnot(identical(names(a),names(b)),sum(a)>0,sum(b)>0)
  m <- (a+b)/2
  kl <- function(x){i <- x>0;sum(x[i]*log2(x[i]/m[i]))}
  data.frame(js_bits=(kl(a)+kl(b))/2,cosine=sum(a*b)/sqrt(sum(a^2)*sum(b^2)),
    overlap50=length(intersect(leading(a)$word,leading(b)$word)))
}
auc <- function(y,p) {
  a <- sum(y)
  stopifnot(a>0,a<length(y),all(is.finite(p)),length(p)==length(y))
  (sum(rank(p)[y])-a*(a+1)/2)/a/(length(y)-a)
}
within_books <- function(y,p,h){
  u <- split(seq_along(h),h)
  v <- vapply(u,function(i) if(any(y[i])&&any(!y[i]))auc(y[i],p[i]) else NA_real_,numeric(1))
  c(n=sum(!is.na(v)),avg=if(any(!is.na(v)))mean(v,na.rm=TRUE) else NA_real_)
}
# Use training marginals only. Recompute row lengths after dropping hidden spellings.
transform6 <- function(x,freq,hide){
  word <- sub("_[^_]+$","",names(freq))
  keep <- which(freq>0 & !word%in%hide)
  k <- head(keep[order(-freq[keep],names(freq)[keep],method="radix")],30000)
  stopifnot(!any(word[k]%in%hide))
  z <- as(dfm_ppmi_worker(x[,k,drop=FALSE],freq[k]/sum(freq[k]),sum(freq[k])),"dgCMatrix")
  stopifnot(identical(colnames(z),names(freq)[k]),all(is.finite(z@x)))
  z
}
elastic6 <- function(z,truth,role,weight,eligible,h){
  tr <- which(eligible & role=="train")
  ca <- which(eligible & role=="calibrate")
  te <- which(eligible & role=="test")
  for(i in list(tr,ca,te))stopifnot(any(truth[i]),any(!truth[i]))
  fit <- glmnet(z[tr,,drop=FALSE],as.integer(truth[tr]),weights=weight[tr],family="binomial",
          alpha=.1,nlambda=cfg$lambda_count,lambda.min.ratio=cfg$lambda_ratio)
  stopifnot(fit$jerr==0)
  pred <- predict(fit,z[ca,,drop=FALSE],type="response")
  val <- apply(pred,2,function(p)ap(truth[ca],p))
  best <- which.max(val)
  score <- as.vector(predict(fit,z[te,,drop=FALSE],type="response",s=fit$lambda[best]))
  s <- v2_score(list(cal=pred[,best],test=score),"elastic",truth[ca],truth[te])
  bybook <- within_books(truth[te],score,h[te])
  message("Selected ",best," calibration AP ",val[best]," test AP ",s$ap," converged ",s$converged," min/max weight ",min(fit$beta[,best])," ",max(fit$beta[,best]))
  stopifnot(s$converged,abs(auc(truth[te],score)-s$roc)<1e-8,abs(ap(truth[te],score)-s$ap)<1e-8)
  s <- data.frame(train_books=length(unique(h[tr])),train_pages=length(tr),train_pos=sum(truth[tr]),
    cal_books=length(unique(h[ca])),cal_pages=length(ca),cal_pos=sum(truth[ca]),
    test_books=length(unique(h[te])),pages=length(te),hits=sum(truth[te]),prevalence=mean(truth[te]),
    both_books=unname(bybook[1]),book_auc=unname(bybook[2]),features=ncol(z),
    lambda=fit$lambda[best],step=best,path=length(val),cal_ap=val[best],s)
  list(metrics=s,beta=setNames(as.numeric(fit$beta[,best]),colnames(z)),score=score)
}
run_draw <- function(id){
  # Interleave train draws within frame and year for predictable paired job costs.
  year <- years[id%/%15+1]
  frame <- frames[id%/%5%%3+1]
  draw <- id%%5+1
  dest <- sprintf("results/fit-%s-%s-%d.rds",year,frame,draw)
  if(file.exists(dest))return(dest)
  set.seed(62801L+id)
  d <- load_meta(year)
  m <- d$m[d$m$frame==frame & d$m$draw%in%c(0,draw),]
  stopifnot(!anyDuplicated(m$bib),sum(m$role=="train")==1500,sum(m$role=="calibrate")==120,
            sum(m$role=="test")==200)
  rows <- which(d$r$htid%in%m$htid)
  r <- d$r[rows,]
  x <- read_x(d,rows)
  rm(d)
  gc()
  train <- r$role=="train"
  test <- r$role=="test"
  truth <- labels(r$mask)
  w <- ifelse(train & r$mask==0,16,1)
  freq <- setNames(as.numeric(crossprod(x,w*train)),colnames(x))
  metrics <- ranks <- sims <- transfers <- list()
  co <- as.data.frame(table(factor(r$mask[test],levels=0:7)))
  names(co) <- c("pattern","pages")
  co$pattern <- as.integer(as.character(co$pattern))
  add <- function(z,t,mask,other=""){
    key <- paste(t,other,mask)
    info <- data.frame(target=t,other=other,mask=mask)
    metrics[[key]] <<- cbind(info,z$metrics)
    top <- leading(profile6(z$beta))
    stopifnot(!any(top$word%in%if(mask=="exact")t else terms6))
    if(nrow(top))ranks[[key]] <<- data.frame(target=t,other=other,mask=mask,top)
    if(nzchar(other)){
      reverse <- leading(profile6(-z$beta))
      if(nrow(reverse))ranks[[paste0(key,"-")]] <<- data.frame(target=other,other=t,mask=mask,reverse)
    }
    message(year," ",frame," ",draw," ",key," ",round(z$metrics$ap,4))
  }
  # Excluding only the target is a separate reference fit for each noun.
  for(t in terms6){
    z <- transform6(x,freq,t)
    a <- elastic6(z,truth[,t],r$role,w,rep(TRUE,nrow(x)),r$htid)
    add(a,t,"exact")
    rm(z,a)
    gc()
  }
  z <- transform6(x,freq,terms6)
  rm(x)
  gc()
  scores <- profiles <- list()
  for(t in terms6){
    a <- elastic6(z,truth[,t],r$role,w,rep(TRUE,nrow(z)),r$htid)
    add(a,t,"shared")
    scores[[t]] <- a$score
    profiles[[t]] <- profile6(a$beta)
  }
  for(pair in pairs6){
    t <- pair[1]
    b <- pair[2]
    message("Starting direct ",year," ",frame," ",draw," ",t," ",b)
    a <- elastic6(z,truth[,t],r$role,w,xor(truth[,t],truth[,b]),r$htid)
    add(a,t,"pair",b)
    sims[[paste(t,b)]] <- data.frame(target=t,other=b,compare6(profiles[[t]],profiles[[b]]))
  }
  for(t in terms6)for(b in setdiff(terms6,t))for(scope in c("all","source_absent")){
    ok <- if(scope=="all")rep(TRUE,sum(test)) else !truth[test,t]
    y <- truth[test,b][ok]
    p <- scores[[t]][ok]
    own <- scores[[b]][ok]
    transfers[[paste(t,b,scope)]] <- data.frame(source=t,target=b,scope=scope,pages=length(y),hits=sum(y),
       prevalence=mean(y),ap=ap(y,p),own_ap=ap(y,own),roc=auc(y,p),own_roc=auc(y,own))
  }
  combine <- function(z)do.call(rbind,unname(z))
  ans <- list(year=year,frame=frame,draw=draw,metrics=combine(metrics),ranks=combine(ranks),
              similarities=combine(sims),transfer=combine(transfers),patterns=co)
  write_result(ans,dest)
}
if(sys.nframe()==0L)paired(as.integer(commandArgs(TRUE)[1]),run_draw)
