# Repeat only the common-mask outcome fits on the first draw of every frame and period.
# The first 35 penalties have the original spacing. Extend the path by 20 steps.
source("v6/fit.R")
cfg$lambda_ratio <- cfg$lambda_ratio^(54/34)
cfg$lambda_count <- 55L
sensitivity <- function(id){
  year <- years[id%/%3+1]
  frame <- frames[id%%3+1]
  dest <- sprintf("checks/extension-%s-%s.rds",year,frame)
  if(file.exists(dest))return(dest)
  d <- load_meta(year)
  m <- d$m[d$m$frame==frame & d$m$draw%in%0:1,]
  rows <- which(d$r$htid%in%m$htid)
  r <- d$r[rows,]
  x <- read_x(d,rows)
  rm(d)
  train <- r$role=="train"
  truth <- labels(r$mask)
  w <- ifelse(train & r$mask==0,16,1)
  freq <- setNames(as.numeric(crossprod(x,w*train)),colnames(x))
  z <- transform6(x,freq,terms6)
  rm(x)
  gc()
  weights <- scores <- list()
  for(t in terms6){
    fit <- elastic6(z,truth[,t],r$role,w,rep(TRUE,nrow(z)),r$htid)
    scores[[t]] <- data.frame(year,frame,target=t,fit$metrics)
    weights[[t]] <- profile6(fit$beta)
  }
  sims <- lapply(pairs6,function(p)data.frame(year,frame,target=p[1],other=p[2],
        compare6(weights[[p[1]]],weights[[p[2]]])))
  write_result(list(scores=do.call(rbind,scores),sim=do.call(rbind,sims)),dest)
}
paired(as.integer(commandArgs(TRUE)[1]),sensitivity)
