# Pre-staged, immutable EF shards are the boundary between host Python and R.
v2_files <- function(year, cfg) {
  stem <- if(year %in% cfg$anchors) "anchor/results" else "results"
  plan <- read.csv("design/plan.csv")
  n <- if(year %in% cfg$anchors) 16L else plan$shards[plan$year==year]
  stopifnot(length(n)==1,n>0)
  c("design/plan.csv",sprintf("design/%s-%d.tsv",c("members","draw"),year),
    if(year %in% cfg$anchors) "anchor/results/draw.tsv" else sprintf("results/%d.complete",year),
    file.path(stem,sprintf("shard-%02d-%d.tsv",seq_len(n)-1L,year)),
    file.path(stem,paste0(year,c(".bin",".tsv",".vocab"))))
}

v2_load <- function(year,files,cfg) {
  stopifnot(identical(files,v2_files(year,cfg)),all(file.exists(files)))
  plan <- read.csv(files[1])
  plan <- plan[plan$year==year,]
  stopifnot(nrow(plan)==1,plan$year==year)
  m <- read.delim(files[2],colClasses="character")
  a <- read.delim(files[3],colClasses="character")
  check_book_roles(a)
  m$position <- as.integer(m$position)
  m$rep <- as.integer(m$rep)
  stopifnot(!anyDuplicated(m[c("rep","bib")]),!anyDuplicated(m[c("rep","position")]),
            all(m$period==year),all(a$period==year),all(table(m$rep)==plan$cap),
            min(m$position)==1,max(m$position)==plan$cap,
            setequal(m$rep,seq_len(cfg$repeats)),
            setequal(m$htid,a$htid[a$role=="train"]),
            identical(m$bib,a$bib[match(m$htid,a$htid)]),
            sum(a$role=="test")==plan$test,sum(a$role=="calibrate")==plan$calibrate)
  if(plan$anchor) {
    prior <- read.delim(files[4],colClasses="character")
    prior <- prior[prior$period==year,]
    stopifnot(identical(prior$htid,a$htid),identical(prior$role,a$role))
  }
  audits <- grep("shard-",files,value=TRUE)
  audit <- do.call(rbind,lapply(audits,read.delim,header=FALSE,
                               col.names=c("htid","eligible","positive","emitted")))
  stopifnot(!anyDuplicated(audit$htid),setequal(audit$htid,a$htid))
  if(plan$anchor) {
    old <- setwd("anchor")
    on.exit(setwd(old))
  }
  d <- read_period(year,a)
  stopifnot(!anyDuplicated(d$rows[c("htid","seq")]),
            identical(tabulate(match(d$rows$htid,audit$htid),nrow(audit)),audit$emitted),
            all(d$rows$tier %in% 0:2),!any(startsWith(colnames(d$x),"democracy_")))
  d$plan <- plan
  d$members <- m
  d$draw <- a
  d$audit <- audit
  d
}

v2_grid <- function(plan,cfg) {
  caps <- unique(c(plan$cap,plan$previous,plan$following))
  simple <- expand.grid(rep=seq_len(cfg$repeats),cap=caps,mask=c(FALSE,TRUE),
                        stringsAsFactors=FALSE)
  simple$tree <- plan$anchor & !simple$mask & simple$cap==plan$cap
  simple
}

v2_period <- function(year,files,cfg,workers=1L) {
  d <- v2_load(year,files,cfg)
  grid <- v2_grid(d$plan,cfg)
  r <- d$rows
  truth <- r$tier==0L
  ca <- which(r$role=="calibrate")
  te <- which(r$role=="test")
  stopifnot(identical(unlist(cfg$engines),c("elastic","multinomial")),cfg$mask_family,
            cfg$benchmark=="xgboost",cfg$negatives==3,workers %in% 1:4)
  fit_one <- function(i) {
    row <- grid[i,]
    set.seed(cfg$seed+year*100L+i)
    b <- d$members
    books <- b$htid[b$rep==row$rep & b$position<=row$cap]
    tr <- which(r$htid %in% books)
    y <- truth[tr]
    stopifnot(length(books)==row$cap,all(r$role[tr]=="train"))
    info <- data.frame(year,rep=row$rep,cap=row$cap,primary=row$cap==d$plan$cap,
                       mask=row$mask,contributing=length(unique(r$htid[tr])),
                       train_pages=length(tr),train_pos=sum(y),cal_pages=length(ca),
                       cal_pos=sum(truth[ca]),test_pages=length(te),test_pos=sum(truth[te]))
    engines <- c(cfg$engines,if(row$tree) cfg$benchmark)
    if(any(vapply(list(y,truth[ca],truth[te]),function(u)length(unique(u))<2,logical(1)))) {
      return(lapply(engines,function(engine)
        list(metrics=data.frame(info,engine,status="one_class"))))
    }
    x <- d$x[tr,,drop=FALSE]
    v <- pilot_vocab(x,cfg$vocabulary,mask=row$mask)
    stopifnot(length(v)>1,!row$mask || !any(startsWith(v,"democra")))
    x <- x[,v,drop=FALSE]
    valid <- d$x[ca,v,drop=FALSE]
    test <- d$x[te,v,drop=FALSE]
    lapply(engines,function(engine) {
      fit <- switch(engine,
        elastic=v2_elastic(x,y,valid,test,truth[ca],cfg),
        multinomial=v2_multinomial(x,y,valid,test),
        xgboost=v2_xgb(x,y,valid,test,truth[ca]))
      scores <- v2_score(fit,engine,truth[ca],truth[te])
      stopifnot(is.finite(scores$ap))
      message(year," ",row$rep," ",row$cap," mask=",row$mask," ",engine," AP ",round(scores$ap,5))
      list(metrics=data.frame(info,engine,status="scored",selected=fit$selected,scores),
           beta=fit$beta,intercept=fit$intercept,freq=fit$freq)
    })
  }
  gc()
  blocks <- parallel::mclapply(seq_len(nrow(grid)),fit_one,mc.cores=workers,mc.preschedule=FALSE)
  if(any(vapply(blocks,function(x)is.null(x)||inherits(x,"try-error"),logical(1)))) {
    stop("Fit failed. See the job log for ",year)
  }
  models <- do.call(c,blocks)
  metrics <- dplyr::bind_rows(lapply(models,"[[","metrics"))
  stopifnot(nrow(metrics)==nrow(grid)*2+sum(grid$tree),
            !anyDuplicated(metrics[c("rep","cap","mask","engine")]))
  # Never retain the page matrix in a targets object.
  path <- sprintf("results/period-%d.rds",year)
  saveRDS(list(plan=d$plan,metrics=metrics,models=models,
               pages=colSums(d$audit[c("eligible","positive","emitted")])),paste0(path,".part"))
  stopifnot(file.rename(paste0(path,".part"),path))
  path
}
