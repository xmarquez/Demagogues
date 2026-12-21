# One fitted classifier and one fixed evaluation protocol per book draw.
v2_multinomial <- function(x, y, ca, te) {
  stopifnot(length(y)==nrow(x),is.logical(y),any(y),any(!y),
            identical(colnames(x),colnames(ca)),identical(colnames(x),colnames(te)))
  pos <- Matrix::colSums(x[y,,drop=FALSE])+1
  neg <- Matrix::colSums(x[!y,,drop=FALSE])+1
  beta <- log(pos/sum(pos))-log(neg/sum(neg))
  intercept <- qlogis(mean(y))
  score <- function(m) as.numeric(m %*% beta)+intercept
  list(beta=beta,intercept=intercept,cal=score(ca),test=score(te),selected=NA_real_)
}

v2_elastic <- function(x,y,ca,te,truth_ca,cfg) {
  freq <- Matrix::colSums(x)
  weight <- function(z) as(dfm_ppmi_worker(z,freq/sum(freq),sum(freq)),"dgCMatrix")
  model <- glmnet::glmnet(weight(x),as.integer(y),family="binomial",alpha=cfg$alpha,
                         nlambda=cfg$lambda_count,lambda.min.ratio=cfg$lambda_ratio)
  pred <- predict(model,weight(ca),type="response")
  event <- factor(truth_ca,levels=c(FALSE,TRUE))
  best <- which.max(apply(pred,2,function(p)
    yardstick::average_precision_vec(event,p,event_level="second")))
  lambda <- model$lambda[best]
  list(beta=setNames(as.numeric(model$beta[,best]),colnames(x)),intercept=model$a0[best],
       freq=freq,selected=lambda,cal=pred[,best],
       test=as.vector(predict(model,weight(te),s=lambda,type="response")))
}

v2_xgb <- function(x,y,ca,te,truth_ca) {
  dm <- function(a,b) xgboost::xgb.DMatrix(a,label=as.numeric(b),nthread=1)
  validation <- dm(ca,truth_ca)
  model <- xgboost::xgb.train(list(objective="binary:logistic",max_depth=6,eta=.05,
    subsample=.5,colsample_bytree=.5,lambda=.5,eval_metric="aucpr",nthread=1,
    tree_method="hist"),dm(x,y),nrounds=180,evals=list(validation=validation),
    early_stopping_rounds=15,maximize=TRUE,verbose=0)
  best <- which.max(attr(model,"evaluation_log")[[2]])
  stopifnot(length(best)==1)
  # XGBoost 3.1 uses a one-based, inclusive prediction range.
  predict_at_best <- function(m) as.numeric(predict(model,m,iterationrange=c(1L,best)))
  list(selected=best,cal=predict_at_best(validation),
       test=predict_at_best(xgboost::xgb.DMatrix(te,nthread=1)))
}

v2_score <- function(fit,engine,truth_ca,truth_te) {
  # Bayes uses log odds directly so extreme posterior probabilities do not tie.
  logit <- function(z) if(engine=="multinomial") z else qlogis(pmin(1-1e-7,pmax(z,1e-7)))
  stopifnot(length(fit$cal)==length(truth_ca),length(fit$test)==length(truth_te),
            all(is.finite(fit$cal)),all(is.finite(fit$test)))
  cut <- pilot_cutoff(truth_ca,fit$cal)
  pred <- fit$test>=cut
  tp <- sum(pred & truth_te)
  x <- logit(fit$cal)
  correction <- glm(y~x,data=data.frame(y=truth_ca,x=x),family=binomial())
  mapping <- coef(correction)
  if (is.na(mapping[2])) mapping[2] <- 0
  p <- plogis(mapping[1]+mapping[2]*logit(fit$test))
  y <- factor(truth_te,levels=c(FALSE,TRUE))
  data.frame(ap=yardstick::average_precision_vec(y,fit$test,event_level="second"),
             roc=yardstick::roc_auc_vec(y,fit$test,event_level="second"),
             precision=if(sum(pred)) tp/sum(pred) else NA_real_,
             recall=tp/sum(truth_te), f1=2*tp/(sum(pred)+sum(truth_te)),
             brier=mean((p-truth_te)^2),loss=-mean(log(pmax(1e-15,ifelse(truth_te,p,1-p)))),
             cutoff=cut,cal_intercept=unname(mapping[1]),cal_slope=unname(mapping[2]),
             converged=correction$converged)
}
