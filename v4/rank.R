# Use only positive coefficient mass for linear readers, total split gain for trees.
# Sum over POS variants before ranking, and retain separate POS rankings.
ranked <- function(w,n=50L,target="democracy") {
  stopifnot(!is.null(names(w)),all(is.finite(w)),!anyDuplicated(names(w)))
  w <- w[w>0]
  if(!length(w)) return(NULL)
  terms <- sub("_[^_]+$","",names(w))
  tags <- substr(sub("^.*_","",names(w)),1,2)
  stopifnot(!any(terms==target),all(tags %in% c("nn","jj","vb")))
  bind_rows(lapply(c("all","nn","jj","vb"),function(tag){
    ix <- if(tag=="all") rep(TRUE,length(w)) else tags==tag
    if(!any(ix))return(NULL)
    a <- rowsum(matrix(unname(w[ix])),terms[ix],reorder=FALSE)
    key <- rownames(a)
    i <- head(order(-a[,1],key,method="radix"),n)
    data.frame(pos=tag,word=key[i],rank=seq_along(i),mass=a[i,1]/sum(a))
  }))
}
