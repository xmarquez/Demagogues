library(xgboost)
stopifnot(as.character(packageVersion("xgboost"))=="3.1.2.1")
grid <- tree_grid()
fit_tree <- function(i) {
  set.seed(seed)
  p <- grid[i,]
  threads <- if(screen) 1L else as.integer(Sys.getenv("V3_TREE_THREADS","2"))
  cols <- seq_len(min(ncol(d$x),30000))
  dm <- function(x,y) xgb.DMatrix(x[,cols,drop=FALSE],label=as.numeric(y),nthread=threads)
  ca <- dm(d$ca,d$cy)
  train <- dm(d$x,d$y)
  limit <- if(screen) 120L else 600L
  fit <- xgb.train(list(objective="binary:logistic",max_depth=p$depth,eta=p$eta,
      subsample=p$rows,colsample_bytree=p$cols,lambda=p$reg,min_child_weight=p$child,
      eval_metric="aucpr",nthread=threads,tree_method="hist"),train,nrounds=limit,
      evals=list(validation=ca),early_stopping_rounds=if(screen) 15L else 35L,
      maximize=TRUE,verbose=0)
  log <- attr(fit,"evaluation_log")[[2]]
  best <- which.max(log)
  pred <- function(m,n) as.numeric(predict(fit,m,iterationrange=c(1L,n)))
  message(year," ",draw," tree ",i," stopped at ",length(log)," best ",best)
  if(screen) return(data.frame(year,i,p,best,ap=ap(d$cy,pred(ca,best))))
  te <- xgb.DMatrix(d$te[,cols,drop=FALSE],nthread=threads)
  score <- function(tag,n) evaluate(tag,i,pred(ca,n),pred(te,n),TRUE,n)
  metrics <- score(mode,best)
  if(mode=="long"){
    # Reconstruct the 15-round patience and 180-round ceiling on this same path.
    step <- seq_along(log)
    last <- cummax(ifelse(log>c(-Inf,head(cummax(log),-1)),step,0))
    end <- min(180L,length(log),which(step-last>=15))
    metrics <- rbind(metrics,score("original_tree",which.max(log[seq_len(end)])))
  }
  list(metrics=metrics,log=log,grid=p)
}
if(screen) {
  output <- do.call(rbind,paired((id%%5)*6+1:6,fit_tree))
} else {
  choice <- if(mode=="long") 1L else as.integer(readLines("v3/winner.txt",n=1))
  output <- fit_tree(choice)
  print(output$metrics)
}
