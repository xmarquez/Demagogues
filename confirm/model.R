source("confirm/common.R")
suppressPackageStartupMessages(library(glmnet))
year <- as.integer(commandArgs(TRUE)[1])
d <- load_draw(year)
r <- d$rows
tr_books <- with(d$draw,htid[role=="train"])
test_books <- with(d$draw,htid[role=="test"])
n <- length(tr_books)
te <- which(r$role=="test")
ca <- which(r$role=="calibrate")
truth <- r$tier==0
test_idx <- match(r$htid[te],test_books)
stopifnot(length(test_books)==200, sum(d$draw$role=="calibrate")==120)
set.seed(13771+year)
w <- cbind(1L,rmultinom(999,length(test_books),rep(1,length(test_books))))
prefix <- paste0("results/",year,"-")
variants <- list(full=n,masked=n,standard=n,baseline=500L)
if (n>2000) variants$intermediate <- 2000L
one <- function(name) {
  cap <- variants[[name]]
  tr <- which(r$htid %in% head(tr_books,cap) & (r$tier<=1 | name %in% c("full","masked")))
  y <- truth[tr]
  x <- d$x[tr,,drop=FALSE]
  v <- pilot_vocab(x,30000L,mask=name=="masked")
  x <- x[,v,drop=FALSE]
  freq <- colSums(x)
  weight <- function(x) as(dfm_ppmi_worker(x,freq/sum(freq),sum(freq)),"dgCMatrix")
  model <- glmnet(weight(x),as.integer(y),family="binomial",alpha=.5,nlambda=35,lambda.min.ratio=.04)
  pred <- predict(model,weight(d$x[ca,v]),type="response")
  event <- factor(truth[ca],levels=c(FALSE,TRUE))
  best <- which.max(apply(pred,2,function(p) yardstick::average_precision_vec(event,p,event_level="second")))
  cal <- pred[,best]
  lambda <- model$lambda[best]
  p <- as.vector(predict(model,weight(d$x[te,v]),s=lambda,type="response"))
  beta <- setNames(as.numeric(model$beta[,best]),v)
  if (name %in% c("full","masked")) {
    saveRDS(list(freq=freq,beta=beta,intercept=model$a0[best]),
            paste0(prefix,name,"-reader.rds"))
  }
  scores <- pilot_metrics(truth[te],p,truth[ca],cal)
  boot <- book_ap(truth[te],p,test_idx,w)
  stopifnot(all(is.finite(boot)), abs(boot[1]-scores$ap)<1e-8)
  top <- head(sort(beta[beta>0],decreasing=TRUE),100)
  message(year," ",name," AP=",round(scores$ap,4))
  memory_log()
  list(metrics=data.frame(year,method=name,cap,contributing=length(unique(r$htid[tr])),
                          train_pages=length(tr),test_books=length(unique(test_idx)),
                          calibration_books=length(unique(r$htid[ca])),lambda,scores),
       terms=data.frame(year,method=name,term=names(top),beta=unname(top)),
       boot=data.frame(year,method=name,replicate=0:999,ap=boot))
}
out <- pair_jobs(names(variants),one)
for (field in names(out[[1]])) {
  write.csv(do.call(rbind,lapply(out,"[[",field)),paste0(prefix,field,".csv"),row.names=FALSE)
}
write.csv(aggregate(cbind(volumes,eligible,positive,emitted)~role,
                    transform(d$draw,volumes=1L), sum),paste0(prefix,"audit.csv"),row.names=FALSE)
memory_log()
