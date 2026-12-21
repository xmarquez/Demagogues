# Context-specific models on one common bibliography split in each decade.
suppressPackageStartupMessages(library(glmnet))
plan <- read.csv("v4/design.csv")
books <- read.delim("v4/context.tsv",colClasses="character")
years <- unique(plan$year)
terms <- unique(plan$term)
read_pool <- function(y,k){
  path <- sprintf("checks/m-%d-%d",y,k)
  rows <- read.delim(paste0(path,".tsv"),header=FALSE,col.names=c("htid","seq","role","yes","mask","size"),
                     colClasses=c("character","character",rep("integer",4)))
  v <- readLines(paste0(path,".vocab"),encoding="UTF-8")
  counts <- sum(rows$size)
  tokens <- readBin(paste0(path,".bin"),integer(),n=counts,size=4,endian="little")
  b <- books[match(rows$htid,books$htid),]
  stopifnot(!anyNA(b),all(b$year==y),all(b$role==rows$role),!anyDuplicated(rows[c("htid","seq")]),
            !anyDuplicated(v),!"democracy" %in% v,length(tokens)==counts)
  rows$bib <- b$bib
  list(r=rows,x=sparseMatrix(i=rep.int(seq_len(nrow(rows)),rows$size),j=tokens,x=1,
                            dims=c(nrow(rows),length(v)),dimnames=list(NULL,v)))
}
pick <- function(ix,n) ix[sample.int(length(ix),n)]
# Compare rankings with ties under whole-record bootstrap weights.
rank_ap <- function(y,score){
  ix <- order(score,decreasing=TRUE)
  ends <- which(!duplicated(score[ix],fromLast=TRUE))
  actual <- y[ix]
  function(w){
    a <- w[ix]
    tp <- cumsum(a*actual)[ends]
    if(!tail(tp,1))return(NA_real_)
    sum(diff(c(0,tp))*tp/pmax(cumsum(a)[ends],1))/tail(tp,1)
  }
}
compare <- function(y,p,bib){
  funcs <- lapply(p,function(s)rank_ap(y,s))
  idx <- match(bib,unique(bib))
  n <- max(idx)
  score <- function(w) vapply(funcs,function(f) f(w[idx]),numeric(1))
  obs <- score(rep(1,n))
  stopifnot(max(abs(obs-vapply(p,function(s)ap(y,s),numeric(1))))<1e-8)
  runs <- replicate(250,score(tabulate(sample.int(n,n,replace=TRUE),nbins=n)))
  gap <- sweep(runs,2,runs["pooled",],"-")
  q <- t(apply(gap,1,quantile,probs=c(.025,.975),na.rm=TRUE))
  data.frame(method=names(p),ap=obs,delta=obs-obs["pooled"],lo=q[,1],hi=q[,2],
             bootstrap=sum(is.finite(runs[1,])))
}
case <- function(index){
  year <- years[index%%6+1]
  k <- index%/%6
  term <- terms[k+1]
  family_mask <- Sys.getenv("V4_MASK","0")=="1"
  path <- sprintf("results/%s-%d-%s.rds",if (family_mask) "masked" else "context",year,term)
  if(file.exists(path))return(path)
  spec <- plan[plan$year==year & plan$term==term,]
  if(!all(spec$supported))return("insufficient")
  set.seed(317100L+index)
  message("Reading ",year," ",term)
  a <- read_pool(year,k)
  r <- a$r
  mask <- bitwShiftL(1L,k)
  stopifnot(all(bitwAnd(r$mask,mask)>0),
            all(tabulate(r$role[r$yes==1],3)==spec$A),
            all(tabulate(r$role[r$yes==0],3)[2:3]==spec$B[2:3]))
  ca <- which(r$role==2)
  te <- which(r$role==3)
  pos <- which(r$role==1 & r$yes==1)
  neg <- which(r$role==1 & r$yes==0)
  tr <- c(pos,pick(neg,min(3*length(pos),length(neg))))
  sy <- r$yes[tr]==1
  cy <- r$yes[ca]==1
  ty <- r$yes[te]==1
  b <- read_pool(year,10)
  eligible <- bitwAnd(b$r$mask,mask)==0
  stopifnot(all(b$r$role==1),sum(eligible & b$r$yes==1)==spec$C[1])
  bg <- c(pick(which(eligible & b$r$yes==1),sum(sy)),pick(which(eligible & b$r$yes==0),sum(!sy)))
  stopifnot(all(b$r$yes[bg]==sy),
            !any(c(r$bib[tr],b$r$bib[bg]) %in% r$bib[c(ca,te)]),!any(r$bib[te] %in% r$bib[ca]))
  # The shared lexical vocabulary sees only the two training arms.
  yes <- a$x[tr,,drop=FALSE]
  no <- b$x[bg,,drop=FALSE]
  rm(b)
  counts <- c(Matrix::colSums(yes),Matrix::colSums(no))
  freq <- rowsum(matrix(counts),names(counts),reorder=FALSE)
  terms0 <- rownames(freq)
  vocab <- head(terms0[order(-freq[,1],terms0,method="radix")],10000)
  vocab <- setdiff(vocab,c("democracy",term,terms0[freq[,1]<5]))
  if(family_mask) vocab <- vocab[!startsWith(vocab,"democra")]
  stopifnot(length(vocab)>=2,!term %in% vocab,!"democracy" %in% vocab)
  yes <- align_test(yes,vocab)
  no <- align_test(no,vocab)
  valid <- align_test(a$x[ca,,drop=FALSE],vocab)
  test <- align_test(a$x[te,,drop=FALSE],vocab)
  rm(a)
  gc()
  p <- length(vocab)
  # Interactions are penalised twice as heavily as shared coefficients.
  # The context flag is an unpenalised intercept shift.
  fit <- function(kind){
    joint <- kind %in% c("pooled","interaction")
    x <- if(joint) rbind(no,yes) else if(kind=="separate") yes else no
    y <- if(joint) c(sy,sy) else sy
    penalty <- rep(1,p)
    if(joint){
      x <- cbind(x,flag=rep(0:1,each=length(sy)))
      penalty <- c(penalty,0)
      if(kind=="interaction"){
        x <- cbind(x,rbind(sparseMatrix(i=integer(),j=integer(),x=numeric(),dims=dim(no)),yes))
        penalty <- c(penalty,rep(2,p))
      }
    }
    m <- glmnet(x,y*1L,family="binomial",alpha=.1,nlambda=28,lambda.min.ratio=.025,
                standardize=FALSE,penalty.factor=penalty)
    base <- as.matrix(m$beta[seq_len(p),,drop=FALSE])
    adj <- if(kind=="interaction") as.matrix(m$beta[p+1L+seq_len(p),,drop=FALSE]) else 0*base
    # All assessment pages have the condition, so score main + interaction.
    const <- m$a0 + if(joint) as.numeric(m$beta[p+1,]) else 0
    effective <- base+adj
    score <- sweep(as.matrix(valid%*%effective),2,const,"+")
    ap_ca <- apply(score,2,function(s)ap(cy,s))
    h <- which.max(ap_ca)
    beta <- setNames(effective[,h],vocab)
    list(score=as.numeric(test%*%beta)+const[h],beta=beta,
         changes=setNames(adj[,h],vocab),lambda=m$lambda[h],cal=ap_ca[h],code=m$jerr)
  }
  kinds <- c("absent","separate","pooled","interaction")
  fits <- setNames(lapply(kinds,fit),kinds)
  preds <- lapply(fits,"[[","score")
  metrics <- compare(ty,preds,r$bib[te])
  metrics <- data.frame(year,term,train_pos=sum(sy),train_neg=sum(!sy),
          train_records=length(unique(r$bib[tr])),cal_pos=sum(cy),
          test_pos=sum(ty),test_records=length(unique(r$bib[te])),
          positive_records=length(unique(r$bib[te][ty])),test_pages=length(te),
          prevalence=mean(ty),features=p,metrics,lambda=sapply(fits,"[[","lambda"),
          cal_ap=sapply(fits,"[[","cal"),code=sapply(fits,"[[","code"))
  print(metrics[c("year","term","method","ap","delta","lo","hi","code")])
  weights <- lapply(fits,"[[","beta")
  weights$change <- fits$interaction$changes
  save_ok(list(metrics=metrics,weights=weights),path)
}
pair(2*id+0:1,case)
