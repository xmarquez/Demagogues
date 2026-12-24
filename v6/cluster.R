# Form a common set of contexts without using test pages to learn the vocabulary.
source("v6/shared.R")
prepare_contexts <- function(id){
  y <- years[id+1L]
  set.seed(8826L+y)
  d <- load_meta(y)
  tr <- which(d$r$role=="train" & d$r$mask>0)
  te <- which(d$r$role=="test" & d$r$mask>0)
  stopifnot(length(tr)>=3000L)
  idx <- sort(c(sample(tr,3000),te))
  z <- read_x(d,idx)
  meta <- d$r[idx,c("htid","role","mask")]
  meta$year <- y
  meta$bib <- d$a$bib[match(meta$htid,d$a$htid)]
  for(f in frames)meta[[f]] <- meta$htid%in%d$m$htid[d$m$frame==f]
  stopifnot(all(rowSums(meta[frames])>0),!anyNA(meta))
  lex <- sub("_[^_]+$","",colnames(z))
  keep <- which(!lex%in%terms6)
  words <- unique(lex[keep])
  x <- z %*% sparseMatrix(i=keep,j=match(lex[keep],words),x=1,
        dims=c(ncol(z),length(words)),dimnames=list(NULL,words))
  stopifnot(!any(colnames(x)%in%terms6))
  write_result(list(meta=meta,x=x),sprintf("checks/context-%s.rds",y))
}
paired(as.integer(commandArgs(TRUE)[1]),prepare_contexts)
