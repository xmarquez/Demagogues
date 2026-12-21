suppressPackageStartupMessages(library(xgboost))
stopifnot(as.character(packageVersion("xgboost"))=="3.1.2.1")
fit_draw <- function(d,seed){
  year <- d$year
  draw <- d$draw
  environment(evaluate) <- environment()
  v <- seq_len(min(30000,ncol(d$x)))
  dm <- function(m,y=NULL) xgb.DMatrix(m[,v,drop=FALSE],label=as.numeric(y),nthread=1)
  valid <- dm(d$ca,d$cy)
  model <- xgb.train(list(objective="binary:logistic",max_depth=7,eta=.025,
      subsample=.8,colsample_bytree=.3,lambda=.5,min_child_weight=1,
      eval_metric="aucpr",nthread=1,tree_method="hist"),dm(d$x,d$y),nrounds=600,
      evals=list(validation=valid),early_stopping_rounds=35,maximize=TRUE,verbose=0)
  log <- attr(model,"evaluation_log")[[2]]
  best <- which.max(log)
  pred <- function(m) as.numeric(predict(model,m,iterationrange=c(1L,best)))
  test <- xgb.DMatrix(d$te[,v,drop=FALSE],nthread=1)
  metrics <- evaluate("tree","gain",pred(valid),pred(test),TRUE,best)
  message(year," ",draw," ",best," AP ",metrics$ap)
  # Restrict importance to the trees that made the recorded predictions.
  g <- xgb.importance(model[seq_len(best)],feature_names=colnames(d$x)[v])
  beta <- setNames(g$Gain,g$Feature)
  stopifnot(all(names(beta) %in% colnames(d$x)),all(is.finite(beta)))
  list(metrics=metrics,weights=list(tree=beta),log=log)
}
