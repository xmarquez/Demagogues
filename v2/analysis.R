# Evaluate positive coefficient distributions only within an engine.
# JSD = 1 bit minus the mass-weighted binary entropy on the shared support.
v2_js <- function(p,q) {
  if (!length(p) || !length(q)) return(NA_real_)
  stopifnot(all(p>0),all(q>0),abs(sum(p)-1)<1e-8,abs(sum(q)-1)<1e-8)
  k <- intersect(names(p),names(q))
  a <- p[k]
  b <- q[k]
  max(0,1+sum(a*log2(a/(a+b))+b*log2(b/(a+b)))/2)
}

v2_pairs <- function(left,right=NULL) {
  idx <- if(is.null(right)) t(combn(seq_along(left),2)) else
    as.matrix(expand.grid(seq_along(left),seq_along(right)))
  if(is.null(right)) right <- left
  values <- vapply(seq_len(nrow(idx)),function(i)
    v2_js(left[[idx[i,1]]],right[[idx[i,2]]]),numeric(1))
  mean(values)
}

v2_reference <- function(beta) {
  stopifnot(length(beta)==10)
  p <- lapply(beta,coefficient_mass)
  vapply(seq(1,9,2),function(i)v2_js(p[[i]],p[[i+1]]),numeric(1))
}

v2_analyse <- function(periods,controls,design,archive,out,strict=TRUE) {
  stopifnot(length(periods)>0)
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  saved <- character()
  emit <- function(rows,name) {
    path <- file.path(out,paste0(name,".csv"))
    write.csv(rows,path,row.names=FALSE,fileEncoding="UTF-8")
    saved <<- c(saved,path)
  }
  plan <- read.csv(file.path(design,"plan.csv"))
  if(strict) stopifnot(length(periods)==32,length(controls)==14)
  scores <- counts <- words <- distributions <- membership <- list()
  key <- function(y,n,masked) paste(y,n,masked,sep="_")
  for (file in periods) {
    data <- readRDS(file)
    y <- data$plan$year
    s <- data$metrics
    i <- as.character(y)
    p <- plan[plan$year==y,]
    stopifnot(nrow(p)==1,p$cap==data$plan$cap,all(s$year==y),!anyDuplicated(s[c("engine","mask","rep","cap")]),
              length(data$models)==nrow(s),length(unique(s$test_pages))==1,
              length(unique(s$test_pos))==1,all(s$status=="scored"),
              all(is.finite(s$ap)),all(is.finite(s$loss)),all(s$rep %in% 1:5),
              nrow(s)==20L*length(unique(c(p$cap,p$previous,p$following)))+5L*p$anchor)
    counts[[i]] <- cbind(p,as.data.frame(as.list(data$pages)))
    m <- read.delim(file.path(design,paste0("members-",i,".tsv")),colClasses="character")
    membership[[i]] <- m
    s$entropy_bits <- NA_real_
    s$positive_words <- NA_integer_
    for (j in which(s$engine!="xgboost")) {
      a <- s[j,]
      beta <- data$models[[j]]$beta
      stopifnot(all(is.finite(beta)),!any(startsWith(names(beta),"democracy_")),
                !a$mask || !any(startsWith(names(beta),"democra")))
      mass <- if(any(beta>0)) coefficient_mass(beta) else numeric()
      s$positive_words[j] <- length(mass)
      if(length(mass)) s$entropy_bits[j] <- coefficient_entropy(mass)
      if(a$engine=="elastic") {
        id <- key(y,a$cap,a$mask)
        distributions[[id]][[as.character(a$rep)]] <- mass
      }
      if(a$primary && length(mass)) {
        z <- head(mass,50)
        words[[length(words)+1L]] <- data.frame(year=y,engine=a$engine,rep=a$rep,
          mask=a$mask,word=names(z),rank=seq_along(z),mass=unname(z))
      }
    }
    scores[[i]] <- s
  }
  scores <- dplyr::bind_rows(scores)
  counts <- dplyr::bind_rows(counts)
  ranks <- dplyr::bind_rows(words)
  stopifnot(!anyDuplicated(counts$year),!anyDuplicated(scores[c("year","rep","cap","mask","engine")]))
  if(strict) {
    old <- read.csv(file.path(archive,"fits.csv"))
    old <- subset(old,study=="fit" & unit=="word" & cap==3000)
    check <- merge(old,subset(scores,engine=="elastic" & primary & !mask),by=c("year","rep","cap"))
    stopifnot(nrow(check)==15,max(abs(check$ap.x-check$ap.y))<1e-8,
              all(check$pages==check$test_pages),all(check$positives==check$test_pos))
  }
  emit(counts,"coverage")
  emit(scores,"metrics")
  summary <- scores |>
    dplyr::group_by(year,cap,primary,engine,mask) |>
    dplyr::summarise(reps=dplyr::n(),test_pages=dplyr::first(test_pages),
        positives=dplyr::first(test_pos),prevalence=positives/test_pages,
        sd_ap=sd(ap),ap=mean(ap),f1=mean(f1),roc=mean(roc),loss=mean(loss),brier=mean(brier),
        entropy_sd=sd(entropy_bits),entropy=mean(entropy_bits),.groups="drop")
  stopifnot(all(summary$reps==5))
  emit(summary,"performance")
  support <- ranks |> dplyr::group_by(year,engine,mask,word) |>
    dplyr::summarise(draws=dplyr::n(),median_rank=median(rank),mass=sum(mass)/5,.groups="drop") |>
    dplyr::arrange(year,engine,mask,dplyr::desc(draws),median_rank,word)
  emit(support,"support")
  emit(ranks,"rankings")
  ref <- list()
  if(strict || length(controls)) {
    historical <- read.csv(file.path(archive,"pairs.csv"))
    h <- subset(historical,unit=="word" & study=="disjoint" & cap==3000)
    stopifnot(nrow(h)==15,all(h$keys==0))
    ref <- split(h$js_bits,h$year)
    for (file in controls) {
      z <- readRDS(file)
      draw <- read.delim(file.path(design,paste0("draw-",z$year,".tsv")),colClasses="character")
      train <- draw[draw$role=="train",]
      for(j in seq(1,9,2)) {
        ids <- c(z$ids[[j]],z$ids[[j+1]])
        stopifnot(length(ids)==6000,all(ids %in% train$htid),
                  !anyDuplicated(train$bib[match(ids,train$htid)]))
      }
      ref[[as.character(z$year)]] <- v2_reference(z$beta)
    }
    if(strict) stopifnot(setequal(as.integer(names(ref)),seq(1850,2010,10)))
    emit(dplyr::bind_rows(lapply(names(ref),function(k)
      data.frame(year=as.integer(k),pair=seq_along(ref[[k]]),js=ref[[k]]))),"disjoint")
  }
  overlap <- function(y,n) {
    m <- membership[[as.character(y)]]
    sum(choose(table(m$bib[as.integer(m$position)<=n]),2))/(10*n)
  }
  comparisons <- list()
  for (y in counts$year) {
    if(!(y+10) %in% counts$year) next
    n <- min(counts$cap[counts$year %in% c(y,y+10)])
    for (masked in c(FALSE,TRUE)) {
      a <- distributions[[key(y,n,masked)]]
      b <- distributions[[key(y+10,n,masked)]]
      stopifnot(length(a)==5,length(b)==5)
      between <- v2_pairs(a,b)
      l <- v2_pairs(a)
      r <- v2_pairs(b)
      valid <- !masked && n==3000 && all(as.character(c(y,y+10)) %in% names(ref))
      independent <- if(valid) mean(unlist(ref[as.character(c(y,y+10))])) else NA_real_
      comparisons[[length(comparisons)+1L]] <- data.frame(
        earlier=y,later=y+10,cap=n,mask=masked,between=between,within_earlier=l,within_later=r,
        overlap_earlier=overlap(y,n),overlap_later=overlap(y+10,n),
        excess=between-mean(c(l,r)),disjoint=independent,excess_disjoint=between-independent)
    }
  }
  adj <- dplyr::bind_rows(comparisons)
  if(strict) stopifnot(nrow(adj)==62,sum(is.finite(adj$disjoint))==16)
  emit(adj,"adjacent")
  saved
}
