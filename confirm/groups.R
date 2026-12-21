# Agreement of two partitions, independent of group numbering.
ari <- function(x,y) {
  tab <- table(x,y)
  a <- sum(choose(rowSums(tab),2))
  b <- sum(choose(colSums(tab),2))
  expected <- a*b/choose(sum(tab),2)
  if ((a+b)/2==expected) return(NA_real_)
  (sum(choose(tab,2))-expected)/((a+b)/2-expected)
}

unit_rows <- function(x) Diagonal(x=1/pmax(1e-12,sqrt(rowSums(x^2)))) %*% x

# Normalise the long s, combine POS variants, and exclude the entire word family.
# The contrast is each volume's token distribution on positive pages minus
# its distribution on a matched sample of negative pages.
profiles <- function(d) {
  r <- d$rows
  yes <- r$tier==0L
  id <- match(r$htid,d$draw$htid)
  pos <- tabulate(id[yes],nrow(d$draw))
  neg <- tabulate(id[!yes],nrow(d$draw))
  use <- which(pos>=2 & neg>=1)
  group <- match(id,use)
  eligible <- which(!is.na(group) & !yes & (r$role!="train" | r$tier==1))
  negative <- unlist(lapply(split(eligible,group[eligible]),function(i)
    i[sample.int(length(i),min(pos[id[i[1]]],length(i)))]),use.names=FALSE)
  positive <- which(!is.na(group) & yes)
  terms <- chartr("\u017f","s",sub("_.*$","",colnames(d$x)))
  vocab <- unique(terms[!grepl("^democra",terms)])
  to <- match(terms,vocab)
  map <- sparseMatrix(i=which(!is.na(to)),j=to[!is.na(to)],x=1,
                      dims=c(length(terms),length(vocab)))
  pool <- function(i) {
    z <- sparseMatrix(i=group[i],j=i,x=1,dims=c(length(use),nrow(r))) %*% d$x %*% map
    Diagonal(x=1/pmax(1,rowSums(z))) %*% z
  }
  p <- pool(positive)
  training <- d$draw$role[use]=="train"
  # Every fit needs >=10 supporting volumes. This early pruning uses training only.
  ok <- which(colSums(p[training,]>0)>=10)
  list(books=d$draw[use,],lex=vocab[ok],pos=p[,ok],delta=p[,ok]-pool(negative)[,ok])
}

# List specified before inspecting confirmation clusters. This sensitivity
# test removes common publication terms but leaves the original pages in place.
reference_terms <- c("pp","vol","vols","volume","volumes","edition","editions","ed","eds",
                     "editor","edited","editors","press","university","publisher","publishers",
                     "published","publishing","journal","review","new","york","london","oxford",
                     "cambridge","boston","chicago","macmillan","bibliography","ibid","op","cit",
                     "pages","page","translated","translation","books","book","isbn","chap","chapter")

embed <- function(z,train,clean) {
  hits <- colSums(z$pos[train,,drop=FALSE]>0)
  keep <- which(hits>=max(10,ceiling(.02*length(train))) &
                  !(clean & z$lex %in% reference_terms))
  keep <- head(keep[order(-hits[keep],z$lex[keep],method="radix")],5000)
  X <- unit_rows(z$delta[,keep,drop=FALSE] %*% Diagonal(x=log(length(train)/hits[keep])))
  sv <- irlba::irlba(X[train,],nv=25,maxit=1000)
  score <- as.matrix(unit_rows(X %*% sv$v))
  list(score=score,terms=z$lex[keep],X=X)
}

partition <- function(e,train,k) {
  fit <- kmeans(e$score[train,],centers=k,nstart=8,iter.max=100)
  distances <- sweep(-2*tcrossprod(e$score,fit$centers),2,rowSums(fit$centers^2),"+")
  groups <- max.col(-distances,ties.method="first")
  groups[train] <- fit$cluster
  groups
}
