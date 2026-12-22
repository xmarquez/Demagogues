# Pool six decades in a single unsupervised space. Withhold all test volumes.
source("v6/shared.R")
set.seed(6826)
ks <- c(6L,10L,14L)
norm <- function(x) Diagonal(x=1/pmax(1e-10,sqrt(rowSums(x^2))))%*%x
ari <- function(x,y){
  tab <- table(x,y)
  a <- sum(choose(rowSums(tab),2))
  b <- sum(choose(colSums(tab),2))
  e <- a*b/choose(sum(tab),2)
  (sum(choose(tab,2))-e)/((a+b)/2-e)
}
files <- sprintf("checks/context-%s.rds",years)
freq <- do.call(rbind,lapply(files,function(p){
  z <- readRDS(p)
  df <- colSums(z$x[z$meta$role=="train",,drop=FALSE]>0)
  data.frame(word=names(df),n=as.numeric(df))
}))
freq <- aggregate(n~word,freq,sum)
freq <- subset(freq,n>=30 & n<=9000)
freq <- head(freq[order(-freq$n,freq$word,method="radix"),],6000)
stopifnot(!any(freq$word%in%terms6))
parts <- lapply(files,function(p){
  z <- readRDS(p)
  j <- match(colnames(z$x),freq$word)
  ix <- which(!is.na(j))
  z$x <- z$x %*% sparseMatrix(i=ix,j=j[ix],x=1,dims=c(length(j),nrow(freq)))
  z
})
meta <- do.call(rbind,lapply(parts,"[[","meta"))
x <- do.call(rbind,lapply(parts,"[[","x"))
rm(parts)
gc()
tr <- which(meta$role=="train")
te <- which(meta$role=="test")
stopifnot(length(tr)==18000,!any(meta$bib[tr]%in%meta$bib[te]),all(colSums(x[tr,]>0)==freq$n))
x@x <- 1+log(x@x)
x <- norm(x%*%Diagonal(x=log(length(tr)/freq$n)))
sv <- irlba::irlba(x[tr,],nv=35,maxit=1000)
project <- as.matrix(norm(x%*%sv$v))
ok <- rowSums(project^2)>.5
train <- tr[ok[tr]]
test <- te[ok[te]]
lab <- labels(meta$mask)
fit <- function(index,k,seed){
  set.seed(seed)
  model <- kmeans(project[index,],centers=k,nstart=5,iter.max=150,algorithm="Lloyd")
  d <- sweep(-2*tcrossprod(project,model$centers),2,rowSums(model$centers^2),"+")
  max.col(-d,ties.method="first")
}
books <- unique(meta$bib[train])
subs <- replicate(6,train[meta$bib[train]%in%sample(books,floor(.8*length(books)))],simplify=FALSE)
summarise_k <- function(k){
  full <- fit(train,k,28000+k)
  tests <- parallel::mclapply(1:6,function(i)fit(subs[[i]],k,9000+100*k+i)[test],mc.cores=2)
  stopifnot(all(vapply(tests,length,integer(1))==length(test)))
  agreements <- combn(6,2,function(ix)ari(tests[[ix[1]]],tests[[ix[2]]]))
  stability <- data.frame(k,ari=median(agreements),low=min(agreements),high=max(agreements),
                          train=length(train),test=length(test),omitted_train=sum(!ok[tr]),omitted_test=sum(!ok[te]))
  print(stability)
  groups <- do.call(rbind,lapply(seq_len(k),function(g){
    inside <- train[full[train]==g]
    outside <- train[full[train]!=g]
    delta <- colMeans(x[inside,,drop=FALSE])-colMeans(x[outside,,drop=FALSE])
    data.frame(k,group=g,train=length(inside),terms=paste(freq$word[head(order(-delta),15)],collapse=" "))
  }))
  shares <- diversity <- list()
  for(f in frames)for(y in years)for(t in terms6){
    ix <- te[meta$year[te]==y & meta[[f]][te] & lab[te,t]]
    a <- ix[ok[ix]]
    stopifnot(length(a)>0)
    counts <- table(meta$htid[a],factor(full[a],levels=seq_len(k)))
    set.seed(60101+k*10000+y+100*match(f,frames)+match(t,terms6))
    boot <- rmultinom(500,nrow(counts),rep(1,nrow(counts)))
    for(mode in c("pages","books")){
      p <- if(mode=="books")colMeans(counts/rowSums(counts)) else colSums(counts)/sum(counts)
      bits <- -sum(p[p>0]*log2(p[p>0]))
      weighted <- if(mode=="books")counts/rowSums(counts) else counts
      replicates <- crossprod(boot,weighted)
      replicates <- replicates/rowSums(replicates)
      limits <- quantile(2^(-rowSums(replicates*log2(pmax(replicates,1e-16)))),c(.025,.975),names=FALSE)
      key <- paste(f,y,t,mode)
      shares[[key]] <- data.frame(frame=f,year=y,target=t,k,mode,group=seq_len(k),share=as.numeric(p))
      diversity[[key]] <- data.frame(frame=f,year=y,target=t,k,mode,pages=length(a),
        omitted=length(ix)-length(a),books=nrow(counts),bits,effective=2^bits,low=limits[1],high=limits[2])
    }
  }
  list(stability=stability,groups=groups,shares=do.call(rbind,shares),diversity=do.call(rbind,diversity))
}
z <- lapply(ks,summarise_k)
pooled <- lapply(names(z[[1]]),function(key)do.call(rbind,lapply(z,"[[",key)))
names(pooled) <- names(z[[1]])
out <- "results/context.rds"
if(file.exists(out)){
  ref <- readRDS(out)
  for(name in names(ref))stopifnot(isTRUE(all.equal(ref[[name]],pooled[[name]][names(ref[[name]])],tolerance=1e-8)))
  out <- "results/intervals.rds"
}
write_result(pooled,out)
