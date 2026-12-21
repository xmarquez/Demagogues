source("confirm/common.R")
source("confirm/groups.R")
year <- as.integer(commandArgs(TRUE)[1])
set.seed(18720+year)
z <- profiles(load_draw(year))
invisible(gc())
tr <- which(z$books$role=="train")
held <- which(z$books$role!="train")
stopifnot(length(held)>30)
subsets <- replicate(12,sample(tr,floor(.8*length(tr))),simplify=FALSE)
ks <- 3:7
prefix <- paste0("results/",year,"-")
analyse <- function(clean) {
  set.seed(year+275L)
  mode <- if (clean) "filtered" else "original"
  ref <- embed(z,tr,clean)
  labels <- sapply(ks,function(k) partition(ref,tr,k))
  iterations <- lapply(subsets,function(index) {
    e <- embed(z,index,clean)
    sapply(ks,function(k) partition(e,index,k)[held])
  })
  res <- lapply(seq_along(ks),function(j) {
    k <- ks[j]
    runs <- sapply(iterations,function(x) x[,j])
    agreements <- combn(ncol(runs),2,function(p) ari(runs[,p[1]],runs[,p[2]]))
    current <- labels[,j]
    sets <- lapply(seq_len(k),function(g) {
      inside <- tr[current[tr]==g]
      outside <- tr[current[tr]!=g]
      delta <- colMeans(ref$X[inside,,drop=FALSE])-colMeans(ref$X[outside,,drop=FALSE])
      top <- head(order(-delta),12)
      members <- z$books[inside,]
      other <- held[current[held]==g]
      # Descriptive check only. The assignment itself uses these features.
      data.frame(year,mode,k,group=g,train=length(inside),held=length(other),
                 serial_fraction=mean(members$format=="SE",na.rm=TRUE),
                 england_code=mean(members$place=="enk",na.rm=TRUE),
                 reference_words=sum(ref$terms[top] %in% reference_terms),
                 terms=paste(ref$terms[top],collapse=" "))
    })
    list(groups=do.call(rbind,sets),
         score=data.frame(year,mode,k,training=length(tr),heldout=length(held),
                      ari=median(agreements),q25=unname(quantile(agreements,.25)),
                      q75=unname(quantile(agreements,.75)),min_group=min(table(current[tr]))))
  })
  memory_log()
  list(groups=do.call(rbind,lapply(res,"[[","groups")),score=do.call(rbind,lapply(res,"[[","score")),
       labels=labels)
}
both <- pair_jobs(c(FALSE,TRUE),analyse)
score <- do.call(rbind,lapply(both,"[[","score"))
score$filter_ari <- rep(sapply(seq_along(ks),function(j)
  ari(both[[1]]$labels[held,j],both[[2]]$labels[held,j])),2)
stopifnot(all(is.finite(score$ari)))
write.csv(score,paste0(prefix,"stability.csv"),row.names=FALSE)
write.csv(do.call(rbind,lapply(both,"[[","groups")),paste0(prefix,"groups.csv"),row.names=FALSE)
saveRDS(list(books=z$books,ks=ks,original=both[[1]]$labels,filtered=both[[2]]$labels),
        paste0(prefix,"groups.rds"))
print(score)
memory_log()
