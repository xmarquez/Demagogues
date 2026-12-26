# Rscript --vanilla shared_turns/refits.R after fetching the batch.
source("shared_turns/common.R")
source("shared_turns/pages.R")
set.seed(22122027)
terms <- read.delim("shared_turns/terms.tsv")
rules <- c("books","war","formula","combined")
summary_rows <- list()
score_rows <- list()
word_rows <- list()
page_studies <- setNames(lapply(rules,function(r)list()),rules)
for(y in turn_years){
  p <- original(y,"intersection")
  meta <- metadata(p)
  book <- meta$format=="BK" & meta$gov=="0"
  z <- lapply(1:5,function(i){
    v <- readRDS(file.path(private,"results",sprintf("%s-%s.rds",y,i)))
    stopifnot(v$year==y,v$draw==i,identical(names(v$rules),rules))
    v$rules
  })
  for(rule in rules){
    message(y," ",rule)
    use <- if(rule %in% c("books","combined")) book else rep(TRUE,nrow(p))
    q <- p[use,]
    required <- c(terms6,terms$word[terms$group==rule | rule=="combined"])
    fits <- lapply(1:5,function(i){
      a <- z[[i]][[rule]]
      stopifnot(identical(names(a$fits),terms6),setequal(a$hidden,required),
                nrow(a$pages)==nrow(q),all(a$pages$htid==q$htid),all(a$pages$seq==q$seq),
                all(a$pages$mask==q$mask))
      for(t in terms6) {
        model <- a$fits[[t]]
        m <- model$metrics
        truth <- labels(q$mask)[,t]
        stopifnot(m$step<=m$path,m$path<=75,m$features==30000,m$converged,
          length(model$score)==nrow(q),all(is.finite(model$beta)),
          all(is.finite(model$score)),all(!sub("_[^_]+$","",names(model$beta)) %in% required),
          m$test_books==length(unique(q$htid)),m$pages==nrow(q),m$hits==sum(truth),
          abs(auc(truth,model$score)-m$roc)<1e-4)
        score_rows[[length(score_rows)+1]] <<- data.frame(year=y,rule=rule,draw=i,target=t,
           m[,c("train_books","cal_books","test_books","pages","hits","features","step","path","ap","roc","converged")])
      }
      w <- overlap(a$fits)
      summary_rows[[length(summary_rows)+1]] <<- data.frame(year=y,rule=rule,draw=i,
        df_js=1-sum(w$df),dl_js=1-sum(w$dl),gap=sum(w$gap))
      word_rows[[length(word_rows)+1]] <<- data.frame(year=y,rule=rule,draw=i,
        formula=sum(w$gap[w$word %in% terms$word[terms$group=="formula"]]),
        war=sum(w$gap[w$word %in% terms$word[terms$group=="war"]]))
      a$fits
    })
    page_studies[[rule]][[as.character(y)]] <- study_pages(y,rule,q,fits)
  }
}
metrics <- do.call(rbind,score_rows)
draws <- do.call(rbind,summary_rows)
stopifnot(nrow(metrics)==360,nrow(draws)==120,all(metrics$train_books<=1500),
          all(metrics$cal_books<=120),all(metrics$test_books<=200),
          !anyDuplicated(metrics[c("year","rule","draw","target")]))
check <- do.call(rbind,word_rows)
stopifnot(all(check$war[check$rule %in% c("war","combined")]==0),
          all(check$formula[check$rule %in% c("formula","combined")]==0))
base <- subset(read.csv(file.path(prior,"similarity_draws.csv")),
  frame=="intersection" & year %in% turn_years & mask=="shared" &
    target=="democracy" & comparison=="matched")
old <- merge(subset(base,other=="freedom"),subset(base,other=="liberty"),
   by=c("year","draw"),suffixes=c("_df","_dl"))
baseline <- with(old,data.frame(year=year,rule="baseline",draw=draw,df_js=js_bits_df,dl_js=js_bits_dl,
  gap=js_bits_dl-js_bits_df))
draws <- rbind(baseline,draws)
stopifnot(nrow(draws)==150,all(abs(draws$dl_js-draws$df_js-draws$gap)<1e-9))
means <- aggregate(cbind(df_js,dl_js,gap)~year+rule,draws,mean)
shift <- do.call(rbind,lapply(focal,function(y){
  do.call(rbind,lapply(c("baseline",rules),function(r){
    a <- subset(draws,year==y & rule==r)$gap
    b <- subset(draws,year==y-10 & rule==r)$gap
    c1 <- subset(draws,year==y+10 & rule==r)$gap
    stopifnot(length(a)==5,length(b)==5,length(c1)==5)
    data.frame(year=y,rule=r,previous=mean(b),current=mean(a),following=mean(c1),
      rise=mean(a)-mean(b),next_change=mean(c1)-mean(a),increases=sum(outer(a,b,">")),
      declines_after=sum(outer(a,c1,">")))
  }))
}))
base_score <- read.csv(file.path(output,"baseline_transfer.csv"))
transfer <- do.call(rbind,lapply(page_studies,function(x)do.call(rbind,lapply(x,"[[","rows"))))
stopifnot(nrow(transfer)==48)
for(i in seq_len(nrow(transfer))){
  a <- transfer[i,]
  s <- if(a$rule %in% c("books","combined")) if(a$scope=="all") "books" else "books_neither" else a$scope
  b <- subset(base_score,year==a$year & scope==s)
  stopifnot(nrow(b)==1,b$pages==a$pages,b$eligible==a$eligible,b$positive==a$positive)
}
delta <- do.call(rbind,lapply(rules,function(r)intervals(page_studies[[r]],r)))
save_table(metrics,"refit_scores")
save_table(draws,"gap_draws")
save_table(means,"gap_means")
save_table(shift,"gap_changes")
save_table(transfer,"refit_transfer")
save_table(delta,"refit_changes")
print(shift,digits=4)
print(subset(delta,scope=="all"),digits=4)
print(aggregate(cbind(train_books,cal_books,test_books)~year+rule,metrics,mean))
print(table(metrics$step==metrics$path))
message("Checked 360 refits and all test sets.")
