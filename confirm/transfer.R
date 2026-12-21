source("confirm/common.R")
year <- as.integer(commandArgs(TRUE)[1])
draw <- read.delim("results/draw.tsv",colClasses="character")
check_book_roles(draw)
d <- read_period(year,draw)
ix <- which(d$rows$role=="test")
y <- d$rows$tier[ix]==0L
held <- d$x[ix,,drop=FALSE]
rm(d)
invisible(gc())
sources <- sort(unique(as.integer(draw$period)))
own <- read.csv(paste0("results/",year,"-metrics.csv"))
message("Finished loading ",year," at ",Sys.time())
compare <- function(method) {
  event <- factor(y,levels=c(FALSE,TRUE))
  res <- lapply(sources,function(from) {
    m <- readRDS(paste0("results/",from,"-",method,"-reader.rds"))
    # All observed training predictors contribute to the row denominator.
    # Only non-zero coefficients require the element-wise PPMI transform.
    stopifnot(identical(names(m$freq),names(m$beta)))
    at <- match(names(m$freq),colnames(held))
    have <- which(!is.na(at))
    totals <- rowSums(held[,at[have],drop=FALSE])
    used <- have[m$beta[have]!=0]
    z <- held[,at[used],drop=FALSE]
    N <- sum(m$freq)
    marginal <- rep.int(m$freq[used]/N,diff(z@p))
    z@x <- pmax(0,log((z@x/N)/((totals[z@i+1L]/N)*marginal),base=10))
    pred <- plogis(as.numeric(z %*% m$beta[used])+m$intercept)
    message(year," ",method," ",from," ",Sys.time())
    ap <- yardstick::average_precision_vec(event,pred,event_level="second")
    if (from==year) stopifnot(abs(ap-own$ap[own$method==method])<1e-8)
    data.frame(from,to=year,method,pages=length(y),positive=sum(y),ap)
  })
  memory_log()
  do.call(rbind,res)
}
write.csv(do.call(rbind,pair_jobs(c("full","masked"),compare)),
          paste0("results/",year,"-transfer.csv"),row.names=FALSE)
memory_log()
