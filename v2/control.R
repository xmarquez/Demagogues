# Independent within-decade reference that rules out shared keys within a pair.
# The 3 anchor periods have an existing 5-pair run on the identical pool.
v2_control <- function(year, files, cfg, workers=1L) {
  d <- v2_load(year,files,cfg)
  z <- d$draw[d$draw$role=="train",]
  cap <- d$plan$cap
  stopifnot(cap==3000,length(unique(z$bib))>=2*cap,workers %in% 1:4)
  set.seed(cfg$seed+year)
  pairs <- lapply(seq_len(cfg$repeats),function(i) {
    s <- z[sample.int(nrow(z)),]
    s <- s[!duplicated(s$bib),]
    s <- s[sample.int(nrow(s),2*cap),]
    stopifnot(!anyDuplicated(s$bib))
    list(s$htid[seq_len(cap)],s$htid[cap+seq_len(cap)])
  })
  groups <- do.call(c,pairs)
  r <- d$rows
  y <- r$tier==0
  ca <- which(r$role=="calibrate")
  te <- which(r$role=="test")
  one <- function(ids) {
    tr <- which(r$htid %in% ids)
    x <- d$x[tr,,drop=FALSE]
    v <- pilot_vocab(x,cfg$vocabulary)
    fit <- v2_elastic(x[,v,drop=FALSE],y[tr],d$x[ca,v,drop=FALSE],
                      d$x[te,v,drop=FALSE],y[ca],cfg)
    fit$beta[fit$beta!=0]
  }
  gc()
  beta <- parallel::mclapply(groups,one,mc.cores=workers,mc.preschedule=FALSE)
  stopifnot(length(beta)==2*cfg$repeats,all(vapply(beta,is.numeric,logical(1))))
  path <- sprintf("results/control-%d.rds",year)
  saveRDS(list(year=year,ids=groups,beta=beta),paste0(path,".part"))
  stopifnot(file.rename(paste0(path,".part"),path))
  path
}
