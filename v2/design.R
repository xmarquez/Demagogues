# The July metadata and the three validation decades are pinned file inputs.
v2_design <- function(meta, anchor_draw, anchor_members, cfg) {
  years <- seq(cfg$years[1],cfg$years[2],10)
  set.seed(cfg$seed)
  stopifnot(cfg$repeats==5, length(cfg$years)==2, all(cfg$anchors %in% years),
            max(cfg$train_caps)==3000, cfg$negatives==3, !is.unsorted(cfg$train_caps))
  anchor_draw <- anchor_draw[c("period","htid","bib","role")]
  anchor_draw$period <- as.integer(anchor_draw$period)
  for (v in c("period","rep","position")) anchor_members[[v]] <- as.integer(anchor_members[[v]])
  stopifnot(setequal(unique(anchor_draw$period),cfg$anchors),
            setequal(unique(anchor_members$period),cfg$anchors))
  z <- data.frame(period=as.integer(meta$period),htid=meta$htid,bib=as.character(meta$ht_bib_key))
  stopifnot(!anyDuplicated(z$htid),!anyNA(z$htid))
  k <- match(anchor_draw$htid,z$htid)
  stopifnot(!anyNA(k),all(z$bib[k]==anchor_draw$bib),all(z$period[k]==anchor_draw$period))
  x <- subset(z,period %in% setdiff(years,cfg$anchors) & !is.na(bib) & nzchar(bib) &
              !bib %in% anchor_draw$bib)
  # Within this study a record belongs to only one decade and one role.
  x <- x[order(x$period),]
  x <- x[x$period==x$period[match(x$bib,x$bib)],]
  frames <- split(x,x$period)
  vols <- list(anchor_draw)
  members <- list(anchor_members)
  for (d in frames) {
    keys <- unique(d$bib)
    n <- length(keys)
    # Scale both held-out sets in small periods, leaving most keys for training.
    nt <- min(cfg$test,max(1L,floor(n/5)))
    nc <- min(cfg$calibrate,max(1L,floor(n*.12)))
    ntrain <- max(c(0,cfg$train_caps[cfg$train_caps <= (n-nt-nc)*cfg$train_fraction]))
    if (ntrain<1) stop("Too few keys in ",d$period[1])
    hv <- sample(keys,nt+nc)
    first <- d[sample.int(nrow(d)),]
    h <- first[match(hv,first$bib),]
    h$role <- rep(c("test","calibrate"),c(nt,nc))
    candidates <- d[!d$bib %in% hv,]
    draws <- lapply(seq_len(cfg$repeats),function(i) {
      s <- candidates[sample.int(nrow(candidates)),]
      s <- s[!duplicated(s$bib),]
      data.frame(s[sample.int(nrow(s),ntrain),],rep=i,position=seq_len(ntrain))
    })
    m <- do.call(rbind,draws)
    members[[length(members)+1L]] <- m
    vols[[length(vols)+1L]] <- rbind(h,transform(unique(m[names(z)]),role="train"))
  }
  a <- do.call(rbind,vols)
  b <- do.call(rbind,members)
  check_book_roles(a)
  key_period <- unique(a[c("period","bib")])
  tr <- a[a$role=="train",]
  id <- match(b$htid,tr$htid)
  stopifnot(!anyDuplicated(key_period$bib),!anyDuplicated(b[c("period","rep","bib")]),
            !anyNA(id),all(b$bib==tr$bib[id]),all(b$period==tr$period[id]),
            setequal(tr$htid,b$htid),setequal(a$period,years))
  info <- do.call(rbind,lapply(years,function(y) {
    roles <- a$role[a$period==y]
    r <- b[b$period==y,]
    cap <- max(r$position)
    stopifnot(all(table(r$rep)==cap),length(unique(r$rep))==cfg$repeats,
              !anyDuplicated(r[c("rep","position")]),min(r$position)==1)
    data.frame(year=y,cap=cap,train=sum(roles=="train"),calibrate=sum(roles=="calibrate"),
               test=sum(roles=="test"),anchor=y %in% cfg$anchors)
  }))
  info$previous <- pmin(info$cap,c(info$cap[1],head(info$cap,-1)))
  info$following <- pmin(info$cap,c(tail(info$cap,-1),tail(info$cap,1)))
  list(draw=a,members=b,plan=info)
}

v2_write <- function(design,root) {
  dir.create(root,showWarnings=FALSE,recursive=TRUE)
  ids <- character()
  tasks <- list()
  for (i in seq_len(nrow(design$plan))) {
    row <- design$plan[i,]
    y <- row$year
    # Two single-threaded workers per task. Shards never mix decades.
    d <- design$draw[design$draw$period==y,]
    m <- design$members[design$members$period==y,]
    n <- if(row$anchor) 0L else 2L*ceiling(nrow(d)/1000)
    d$shard <- if(n==0) -1L else (seq_len(nrow(d))-1L) %% n
    if (n>0) tasks[[as.character(y)]] <- data.frame(year=y,first=seq(0,n-2,2))
    design$plan$shards[i] <- n
    for (name in c("draw","members")) {
      path <- file.path(root,paste0(name,"-",y,".tsv"))
      write.table(if(name=="draw") d else m,path,sep="\t",quote=FALSE,row.names=FALSE)
      ids <- c(ids,path)
    }
  }
  write.csv(design$plan,file.path(root,"plan.csv"),row.names=FALSE)
  write.csv(do.call(rbind,tasks),file.path(root,"tasks.csv"),row.names=FALSE)
  c(ids,file.path(root,c("plan.csv","tasks.csv")))
}
