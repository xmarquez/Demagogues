# All choices use calibration books or the independent smaller screening fits.
# Test books are scored only for retained configurations and the paired baselines.
sv <- read.csv("v3/svm.csv",stringsAsFactors=FALSE)
stopifnot(setequal(sv$type,c(1,5)),nrow(sv)==2)
v <- seq_len(30000)
one <- function(task) {
  set.seed(seed)
  if(task %in% c("raw","binary","log")) {
    change <- function(m) {
      if(task=="binary") m@x[] <- 1
      if(task=="log") m@x <- 1+log(m@x)
      m
    }
    x <- change(d$x)
    ca <- change(d$ca)
    pos <- Matrix::colSums(x[d$y,,drop=FALSE])
    neg <- Matrix::colSums(x)-pos
    grid <- expand.grid(smooth=c(.001,.01,.1,.5,1,5),complement=c(FALSE,TRUE),
                        size=c(5000,15000,30000,60000))
    make <- function(j) {
      g <- grid[j,]
      odds <- function(vec) {
        counts <- vec[seq_len(g$size)]+g$smooth
        logp <- log(counts/sum(counts))
        if(g$complement) logp/sum(abs(logp)) else logp
      }
      # Two-class complement scores minus their counterparts, with L1 normalisation.
      odds(pos)-odds(neg)
    }
    grid$cal_ap <- 0
    for(n in unique(grid$size)){
      idx <- which(grid$size==n)
      scores <- as.matrix(ca[,seq_len(n),drop=FALSE] %*% vapply(idx,make,numeric(n)))
      grid$cal_ap[idx] <- apply(scores,2,function(z) ap(d$cy,z))
    }
    grid$weight <- task
    return(grid)
  }
  x <- d$x[,v,drop=FALSE]
  ca <- d$ca[,v,drop=FALSE]
  te <- d$te[,v,drop=FALSE]
  if(startsWith(task,"svm")) {
    g <- sv[sv$type==as.integer(sub("svm","",task)),]
    z <- transform_svm(x,ca,te,g$weight)
    fit <- svm_one(z,g$type,g$cost,g$balanced,TRUE)
    return(list(metrics=evaluate(task,paste(g$weight,g$cost,g$balanced),fit$cal,fit$test),
                beta=fit$beta))
  }
  cfg$alpha <- as.numeric(task)
  fit <- v2_elastic(x,d$y,ca,te,d$cy,cfg)
  list(alpha=cfg$alpha,step=fit$selected,cal_ap=ap(d$cy,fit$cal),fit=fit)
}
items <- c("svm5","0.1","svm1","0.5","0.9","raw","log","binary")
gc()
allfit <- setNames(paired(items,one),items)
nb <- do.call(rbind,allfit[c("raw","log","binary")])
nb_score <- function(g,tag) {
  transform <- function(m){
    m <- m[,seq_len(g$size),drop=FALSE]
    if(g$weight=="binary") m@x[] <- 1
    if(g$weight=="log") m@x <- 1+log(m@x)
    m
  }
  x <- transform(d$x)
  cond <- function(y){
    count <- Matrix::colSums(x[y,,drop=FALSE])+g$smooth
    log(count/sum(count))
  }
  a <- cond(d$y)
  b <- cond(!d$y)
  norm <- function(u) if(g$complement) u/sum(abs(u)) else u
  beta <- norm(a)-norm(b)
  pred <- function(m) as.numeric(transform(m) %*% beta)+qlogis(mean(d$y))
  s <- evaluate(tag,paste(g$weight,g$size,g$smooth,g$complement),pred(d$ca),pred(d$te))
  stopifnot(abs(s$cal_ap-g$cal_ap)<1e-6)
  list(metrics=s,beta=beta,density=exp(a)-exp(b))
}
best <- nb_score(nb[which.max(nb$cal_ap),],"bayes")
base <- nb_score(subset(nb,smooth==1 & !complement & size==30000 & weight=="raw"),"original_bayes")
el <- allfit[c("0.1","0.5","0.9")]
choices <- do.call(rbind,lapply(el,function(u) as.data.frame(u[1:3])))
elastic <- function(tag,j) {
  f <- el[[j]]
  evaluate(tag,f$alpha,f$fit$cal,f$fit$test,TRUE,f$step)
}
i <- which.max(choices$cal_ap)
results <- rbind(best$metrics,base$metrics,elastic("elastic",i),elastic("original_elastic",2),
                 allfit$svm1$metrics,allfit$svm5$metrics)
print(results)
output <- list(metrics=results,nb=nb,choices=choices,
   inputs=c(train=length(d$y),train_pos=sum(d$y),cal=length(d$cy),cal_pos=sum(d$cy)),
   weights=list(bayes=best$beta,difference=best$density,elastic=el[[i]]$fit$beta,
                svm1=allfit$svm1$beta,svm5=allfit$svm5$beta))
